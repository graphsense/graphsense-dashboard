module Support.App exposing
    ( App
    , apiEffects
    , effects
    , expectEffect
    , expectNoEffect
    , expectNoEffects
    , html
    , init
    , initAt
    , internalMsgs
    , mapModel
    , model
    , navigate
    , outMsgs
    , respond
    , respondSearch
    , searchEffects
    , step
    , stepWith
    , steps
    )

{-| Drives the Pathfinder headlessly: real `Update.Pathfinder.update`, real
`View.Pathfinder.view`, no browser and no ports.

Effects are plain data, and every `Effect.Api.Effect` carries the function that
turns a response into a `Msg`, so an API round trip is just "find the effect,
hand it a fixture, feed the resulting Msg back in":

    init
        |> step (UserPushedAddress someId)
        |> respond
            (\eff ->
                case eff of
                    Effect.Api.GetAddressEffect _ toMsg ->
                        Just (toMsg addressFixture)

                    _ ->
                        Nothing
            )
        |> html
        |> Query.has [ Selector.text "1Archive" ]

That covers everything between a user action and the rendered DOM — the part a
browser driver would otherwise have to click through.

**Why Pathfinder and not the whole app:** `Init.init` needs a
`Plugin.Model.Flags` record whose _shape_ is generated from whichever plugins
`config/Config.elm` registers — six on a developer machine, none in CI. There is
no value of that type a test can construct portably. The Pathfinder entry points
take `Plugin.Update.empty` / `Plugin.Model.emptyModelState` instead, so these
tests behave identically everywhere. That also keeps plugin behaviour out of the
picture, which is what you want when testing the core.

-}

import Effect.Api
import Effect.Pathfinder exposing (Effect(..))
import Effect.Search
import Expect exposing (Expectation)
import Html.Styled
import Init.Pathfinder
import Model.Pathfinder exposing (Model)
import Msg.Pathfinder exposing (Msg(..), OutMsg)
import Msg.Search
import Plugin.Model
import Route.Pathfinder exposing (Route)
import Support.Env as Env
import Test.Html.Query as Query
import Update.Pathfinder
import View.Pathfinder



-- THE APP UNDER TEST


{-| The model plus the effects the most recent step produced.
-}
type App
    = App
        { model_ : Model
        , effects_ : List Effect
        , outMsgs_ : List OutMsg
        }


model : App -> Model
model (App app) =
    app.model_


{-| Puts the model into a state no message sequence reaches conveniently — a
graph with nodes at chosen coordinates, say. Effects and out-messages are kept.
-}
mapModel : (Model -> Model) -> App -> App
mapModel f (App app) =
    App { app | model_ = f app.model_ }



-- SETUP


{-| An empty graph, as the user gets on a bare `/pathfinder`.
-}
init : App
init =
    Init.Pathfinder.init
        { snapToGrid = Nothing
        , highlightClusterFriends = Nothing
        , tracingMode = Nothing
        , avoidOverlapingNodes = Nothing
        , graphFilterLimit = Nothing
        , overviewHidden = Nothing
        , recentSearches = []
        }
        |> Tuple.first
        |> (\m -> App { model_ = m, effects_ = [], outMsgs_ = [] })


{-| The same, but deep-linked to `route` — what opening a Pathfinder URL does.
-}
initAt : Route -> App
initAt route =
    let
        (App app) =
            init

        ( routed, produced ) =
            Update.Pathfinder.updateByRoute Env.updateConfig route app.model_
    in
    App { model_ = routed, effects_ = produced, outMsgs_ = [] }



-- DRIVING


{-| Goes to `route` on the current graph — what picking a search result or
following a link inside the app does.
-}
navigate : Route -> App -> App
navigate route (App app) =
    let
        ( routed, produced ) =
            Update.Pathfinder.updateByRoute Env.updateConfig route app.model_
    in
    App { model_ = routed, effects_ = produced, outMsgs_ = [] }


{-| One `Update.Pathfinder.update`, replacing the recorded effects and out-messages
with the new ones.
-}
step : Msg -> App -> App
step msg (App app) =
    let
        ( next, produced, out ) =
            Update.Pathfinder.update Env.updateConfig msg app.model_
    in
    App { model_ = next, effects_ = produced, outMsgs_ = out }


{-| Runs an update function no message reaches in this harness, `fromDeserialized`
say, and records its effects like `step` does.
-}
stepWith : (Model -> ( Model, List Effect )) -> App -> App
stepWith f (App app) =
    let
        ( next, produced ) =
            f app.model_
    in
    App { model_ = next, effects_ = produced, outMsgs_ = [] }


{-| The effects the last step produced.
-}
effects : App -> List Effect
effects (App app) =
    app.effects_


{-| What the last step asked the application shell to do.

This harness has no shell -- it drives the Pathfinder alone -- so nothing acts on
these. Asserting on them is how a test pins that a message reaches the shell at all,
which is precisely what used to be decided by case-branch order in `Update.elm`.

-}
outMsgs : App -> List OutMsg
outMsgs (App app) =
    app.outMsgs_


steps : List Msg -> App -> App
steps msgs app =
    List.foldl step app msgs


{-| Answers the pending API requests.

The callback sees every API effect the last step produced and returns the `Msg`
that response would produce — typically by matching the effect constructor and
applying the continuation it carries to a fixture. Effects it ignores are
dropped, as they would be in a test that does not care about them.

-}
respond : (Effect.Api.Effect Msg -> Maybe Msg) -> App -> App
respond toMsg app =
    apiEffects app
        |> List.filterMap toMsg
        |> (\msgs -> steps msgs app)


{-| Every API request the last step asked for, including the ones nested inside
batched effects.
-}
apiEffects : App -> List (Effect.Api.Effect Msg)
apiEffects (App app) =
    List.concatMap fromEffect app.effects_


{-| Answers the pending search-box requests, the way `respond` answers API
requests. The `Msg.Search.Msg` the callback returns is wrapped the way the
Pathfinder receives it.
-}
respondSearch : (Effect.Search.Effect -> Maybe Msg.Search.Msg) -> App -> App
respondSearch toMsg app =
    searchEffects app
        |> List.filterMap toMsg
        |> List.map SearchMsg
        |> (\msgs -> steps msgs app)


{-| Every search-box request the last step asked for.
-}
searchEffects : App -> List Effect.Search.Effect
searchEffects (App app) =
    List.concatMap searchFromEffect app.effects_


searchFromEffect : Effect -> List Effect.Search.Effect
searchFromEffect eff =
    case eff of
        SearchEffect searchEff ->
            [ searchEff ]

        BatchEffect batched ->
            List.concatMap searchFromEffect batched

        _ ->
            []


{-| Every message the last step asked the shell to feed straight back in, as
`Effect.elm` does for `InternalEffect`. Pair with `steps` to continue a flow that
loops through the update function without touching the network.
-}
internalMsgs : App -> List Msg
internalMsgs (App app) =
    List.concatMap internalFromEffect app.effects_


internalFromEffect : Effect -> List Msg
internalFromEffect eff =
    case eff of
        InternalEffect msg ->
            [ msg ]

        BatchEffect batched ->
            List.concatMap internalFromEffect batched

        _ ->
            []


fromEffect : Effect -> List (Effect.Api.Effect Msg)
fromEffect eff =
    case eff of
        ApiEffect apiEff ->
            [ apiEff ]

        BatchEffect batched ->
            List.concatMap fromEffect batched

        _ ->
            []



-- ASSERTIONS


{-| Asserts that the last step produced at least one effect matching
`predicate`; names the effects it did produce when it did not.
-}
expectEffect : String -> (Effect -> Bool) -> App -> Expectation
expectEffect description predicate (App app) =
    List.any predicate app.effects_
        |> Expect.equal True
        |> Expect.onFail
            ("expected an effect matching \""
                ++ description
                ++ "\", got ["
                ++ (app.effects_ |> List.map name |> String.join ", ")
                ++ "]"
            )


{-| Asserts that no effect of the last step matches `predicate`; names the
effects it did produce when one does. Unlike `expectNoEffects` it passes on an
empty effect list, so it is the right check for "nothing was reported".
-}
expectNoEffect : String -> (Effect -> Bool) -> App -> Expectation
expectNoEffect description predicate (App app) =
    List.any predicate app.effects_
        |> Expect.equal False
        |> Expect.onFail
            ("expected no effect matching \""
                ++ description
                ++ "\", got ["
                ++ (app.effects_ |> List.map name |> String.join ", ")
                ++ "]"
            )


{-| The last step asked the shell for nothing at all.
-}
expectNoEffects : App -> Expectation
expectNoEffects (App app) =
    app.effects_
        |> List.map name
        |> Expect.equalLists []


name : Effect -> String
name eff =
    case eff of
        NavPushRouteEffect _ ->
            "NavPushRouteEffect"

        PluginEffect _ ->
            "PluginEffect"

        ApiEffect _ ->
            "ApiEffect"

        BatchEffect batched ->
            "BatchEffect [" ++ (batched |> List.map name |> String.join ", ") ++ "]"

        CmdEffect _ ->
            "CmdEffect"

        SearchEffect _ ->
            "SearchEffect"

        ErrorEffect _ ->
            "ErrorEffect"

        RepositionTooltipEffect ->
            "RepositionTooltipEffect"

        PostponeUpdateByRouteEffect _ ->
            "PostponeUpdateByRouteEffect"

        ShowNotificationEffect _ ->
            "ShowNotificationEffect"

        InternalEffect _ ->
            "InternalEffect"

        TransactionFilterEffect _ ->
            "TransactionFilterEffect"

        TooltipEffect _ ->
            "TooltipEffect"

        StatusbarLogEffect _ _ ->
            "StatusbarLogEffect"



-- THE RENDERED PAGE


{-| The real `View.Pathfinder.view`, ready for `Test.Html.Query`/`Selector`.

Plugin views get `Plugin.Model.emptyModelState`, so they contribute nothing and
the output does not depend on the local plugin configuration.

-}
html : App -> Query.Single Msg
html (App app) =
    View.Pathfinder.view Plugin.Model.emptyModelState Env.viewConfig app.model_
        |> Html.Styled.div []
        |> Html.Styled.toUnstyled
        |> Query.fromHtml
