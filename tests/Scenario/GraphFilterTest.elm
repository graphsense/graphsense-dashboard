module Scenario.GraphFilterTest exposing (suite)

{-| The on-graph filters, driven through the real update and view: what the
graph shows after a filter changes, and what a filter does not touch (undo
history, the network itself).
-}

import Api.Data
import Dict
import Effect.Api
import Effect.Pathfinder
import Expect exposing (Expectation)
import Fixtures.Api as Fixture
import Html.Attributes
import Html.Styled
import Json.Decode
import Json.Encode
import Model.Graph.Transform as Transform
import Model.Notification as Notification
import Model.Pathfinder.GraphFilter as GraphFilter exposing (Period)
import Model.Pathfinder.Highlighting as Highlighting
import Model.Pathfinder.Id exposing (Id)
import Model.Pathfinder.Overview as Overview
import Model.Pathfinder.SearchBox as SearchBox exposing (Highlight(..))
import Model.Pathfinder.Selection exposing (MultiSelectOptions(..), Selection(..))
import Model.Pathfinder.Tools exposing (ToolbarHovercardType(..))
import Model.Search as Search
import Msg.Pathfinder exposing (Msg(..))
import Msg.Pathfinder.GraphFilter as GraphFilterMsg
import Msg.Pathfinder.Overview as OverviewMsg
import RecordSetter exposing (s_network, s_selection, s_x)
import Route.Pathfinder as Route
import Set
import Support.App as App exposing (App)
import Support.Env as Env
import Support.GraphFilterFixture exposing (accountTx, addr, chain, day, networkOf, usd)
import Test exposing (Test, describe, test)
import Test.Html.Event as Event
import Test.Html.Query as Query
import Test.Html.Selector as Selector exposing (Selector)
import Time
import Util.Annotations as Annotations
import View.Pathfinder.GraphFilter


{-| a --(1000 $)--> b --(5 $)--> c, and d without transfers.
-}
graph : App
graph =
    App.init
        |> App.mapModel (s_network chain)
        -- a first message runs the update pipeline, as any click would
        |> App.step NoOp


{-| The same graph with address d far off to the right, off screen.
-}
farGraph : App
farGraph =
    graph
        |> App.mapModel
            (\m ->
                let
                    network =
                        m.network
                in
                { m | network = { network | addresses = Dict.update (addr "d") (Maybe.map (s_x 500)) network.addresses } }
            )
        |> App.step NoOp


{-| Any priced transfer is tiny under this limit.
-}
tinyOnEverything : App
tinyOnEverything =
    App.init
        |> filter (GraphFilterMsg.UserChangedLimit 1.0e12)
        |> filter GraphFilterMsg.UserToggledHideTiny


withTxFixture : (Api.Data.Tx -> Expectation) -> Expectation
withTxFixture f =
    case Json.Decode.decodeString Api.Data.txDecoder Fixture.txUtxo of
        Ok tx ->
            f tx

        Err e ->
            Expect.fail ("the tx fixture did not decode: " ++ Json.Decode.errorToString e)


txHashOf : Api.Data.Tx -> String
txHashOf tx =
    case tx of
        Api.Data.TxTxUtxo t ->
            t.txHash

        Api.Data.TxTxAccount t ->
            t.txHash


answerTx : Api.Data.Tx -> App -> App
answerTx tx =
    App.respond
        (\eff ->
            case eff of
                Effect.Api.GetTxEffect _ toMsg ->
                    Just (toMsg tx)

                _ ->
                    Nothing
        )


isHiddenNotice : Effect.Pathfinder.Effect -> Bool
isHiddenNotice eff =
    case eff of
        Effect.Pathfinder.ShowNotificationEffect (Notification.Info data) ->
            data.title == Just "1 new transaction is hidden" || data.title == Just "{0} new transactions are hidden"

        _ ->
            False


typeInMainSearch : String -> App -> App
typeInMainSearch q =
    App.mapModel (\m -> { m | search = Search.setQuery q m.search |> (\sr -> { sr | visible = True }) })
        >> App.step NoOp


annotate : String -> String -> App -> App
annotate a note =
    App.mapModel (\m -> { m | annotations = Annotations.set (addr a) note Nothing m.annotations })


openCtrlF : String -> App -> App
openCtrlF q =
    App.mapModel
        (\m ->
            let
                box =
                    SearchBox.empty
            in
            { m | onGraphSearch = { box | visible = True, query = q } }
        )
        >> App.step NoOp


lookOf : String -> App -> Maybe Highlight
lookOf a app =
    Highlighting.forNode (App.model app).highlighting (addr a)


{-| The left half of day `d` on the strip, as if it held a bar.
-}
dayPoint : Int -> GraphFilter.StripPoint
dayPoint d =
    let
        p =
            Period (Time.millisToPosix (day d * 1000)) (Time.millisToPosix (day (d + 1) * 1000 - 1))
    in
    { nearest = Just p, edge = p.from, slot = p }


filter : GraphFilterMsg.Msg -> App -> App
filter =
    GraphFilterMsg >> App.step


expectAddressNodes : Int -> App -> Expectation
expectAddressNodes n =
    App.html
        >> Query.findAll [ Selector.attribute (Html.Attributes.attribute "data-testid" "gs-address-node") ]
        >> Query.count (Expect.equal n)


byTestId : String -> Selector
byTestId =
    Html.Attributes.attribute "data-testid" >> Selector.attribute


openHovercard : App -> Maybe ToolbarHovercardType
openHovercard =
    App.model >> .toolbarHovercard >> Maybe.map Tuple.first


hiddenAddresses : App -> List Id
hiddenAddresses =
    App.model >> .highlighting >> .filter >> .hiddenAddresses >> Set.toList


{-| The time section of the filter popover. The popover itself is a
hovercard, which renders only once the browser has measured its anchor, so
the section is rendered on its own.
-}
popover : App -> Query.Single Msg
popover =
    App.model
        >> View.Pathfinder.GraphFilter.timeSection Env.viewConfig
        >> Html.Styled.toUnstyled
        >> Query.fromHtml


{-| A graph with one transfer per asset in `assets`.
-}
withAssets : List String -> App
withAssets assets =
    App.init
        |> App.mapModel (s_network (networkOf [ "a", "b" ] (assets |> List.indexedMap (\i a -> accountTx ("t" ++ a) "a" "b" a (usd 1) (day i)))))
        |> App.step NoOp


assetsSection : App -> Query.Single Msg
assetsSection =
    App.model
        >> View.Pathfinder.GraphFilter.assetsSection Env.viewConfig
        >> Html.Styled.toUnstyled
        >> Query.fromHtml


{-| A graph with one transfer on each of `days`.
-}
transfersOn : List Int -> App
transfersOn days =
    App.init
        |> App.mapModel (s_network (networkOf [ "a", "b" ] (days |> List.map (\d -> accountTx ("t" ++ String.fromInt d) "a" "b" "eth" (usd 1) (day d)))))
        |> App.step NoOp


{-| Three pauses of 200 days, then 100 days of daily transfers: the folds sit
close together at the left, so their dates would overlap.
-}
bursts : App
bursts =
    transfersOn ([ 0, 201, 402 ] ++ List.range 603 702)


gapCount : App -> Expectation
gapCount =
    popover >> Query.findAll [ byTestId "gs-filter-strip-gap" ] >> Query.count (Expect.equal 3)


tipTexts : Query.Single Msg -> Query.Multiple Msg
tipTexts =
    Query.findAll [ byTestId "gs-filter-strip-tip" ]


suite : Test
suite =
    describe "On-graph filters"
        [ test "without a filter every address is drawn" <|
            \_ -> graph |> expectAddressNodes 4
        , test "hiding tiny transfers removes the address only they reach" <|
            \_ ->
                graph
                    |> filter GraphFilterMsg.UserToggledHideTiny
                    |> Expect.all
                        [ expectAddressNodes 3
                        , hiddenAddresses >> Expect.equal [ addr "c" ]
                        ]
        , test "a period hides the transfers outside it, and the addresses only they reach" <|
            \_ ->
                graph
                    |> filter
                        (GraphFilterMsg.UserChangedPeriod
                            (Just
                                { from = Time.millisToPosix (day 15 * 1000)
                                , until = Time.millisToPosix (day 25 * 1000)
                                }
                            )
                        )
                    |> Expect.all
                        [ expectAddressNodes 3
                        , hiddenAddresses >> Expect.equal [ addr "a" ]
                        ]
        , test "the filter leaves the network itself alone" <|
            \_ ->
                graph
                    |> filter GraphFilterMsg.UserToggledHideTiny
                    |> App.model
                    |> .network
                    |> Expect.equal chain
        , test "grey out instead of hiding draws the address again" <|
            \_ ->
                graph
                    |> filter GraphFilterMsg.UserToggledHideTiny
                    |> filter GraphFilterMsg.UserToggledShowHidden
                    |> expectAddressNodes 4
        , test "reset brings everything back and keeps the limit" <|
            \_ ->
                graph
                    |> filter (GraphFilterMsg.UserChangedLimit 500)
                    |> filter GraphFilterMsg.UserToggledHideTiny
                    |> filter GraphFilterMsg.UserClickedReset
                    |> Expect.all
                        [ expectAddressNodes 4
                        , App.model >> .graphFilter >> .limit >> Expect.equal 500
                        ]
        , test "a selected address the filters hide is hidden and leaves the selection" <|
            \_ ->
                graph
                    |> App.mapModel (s_selection (SelectedAddress (addr "c")))
                    |> filter GraphFilterMsg.UserToggledHideTiny
                    |> Expect.all
                        [ expectAddressNodes 3
                        , hiddenAddresses >> Expect.equal [ addr "c" ]
                        , App.model >> .selection >> Expect.equal NoSelection
                        ]
        , test "an annotated address is filtered like any other" <|
            \_ ->
                graph
                    |> App.mapModel (\m -> { m | annotations = Annotations.set (addr "c") "note" Nothing m.annotations })
                    |> filter GraphFilterMsg.UserToggledHideTiny
                    |> Expect.all
                        [ expectAddressNodes 3
                        , hiddenAddresses >> Expect.equal [ addr "c" ]
                        , App.model >> .highlighting >> .filter >> .greyedAddresses >> Expect.equal Set.empty
                        ]
        , test "a multi-selection keeps what the filters leave on the graph" <|
            \_ ->
                graph
                    |> App.mapModel (s_selection (MultiSelect [ MSelectedAddress (addr "b"), MSelectedAddress (addr "c") ]))
                    |> filter GraphFilterMsg.UserToggledHideTiny
                    |> App.model
                    |> .selection
                    |> Expect.equal (MultiSelect [ MSelectedAddress (addr "b") ])
        , test "select all (Ctrl+A) leaves out what the filters hide" <|
            \_ ->
                let
                    app =
                        graph
                            |> filter GraphFilterMsg.UserToggledHideTiny
                            |> App.step (UserPressedHotkey "a")

                    hidden =
                        (App.model app).highlighting.filter

                    selected =
                        case (App.model app).selection of
                            MultiSelect opts ->
                                opts

                            _ ->
                                []

                    isHidden o =
                        case o of
                            MSelectedAddress a ->
                                Set.member a hidden.hiddenAddresses

                            MSelectedTx t ->
                                Set.member t hidden.hiddenTxs
                in
                Expect.all
                    [ \_ -> List.filter isHidden selected |> Expect.equal []
                    , \_ -> List.member (MSelectedAddress (addr "b")) selected |> Expect.equal True
                    , \_ -> Set.isEmpty hidden.hiddenTxs |> Expect.equal False
                    ]
                    ()
        , test "a transfer added while the filter is on is filtered on arrival" <|
            \_ ->
                graph
                    |> filter GraphFilterMsg.UserToggledHideTiny
                    |> App.mapModel
                        (\m ->
                            let
                                network =
                                    m.network

                                tx =
                                    accountTx "t3" "a" "d" "eth" (usd 1) (day 30)
                            in
                            { m | network = { network | txs = Dict.insert tx.id tx network.txs } }
                        )
                    |> App.step NoOp
                    |> hiddenAddresses
                    |> Expect.equal [ addr "c", addr "d" ]
        , test "filters are not part of undo" <|
            \_ ->
                graph
                    |> filter GraphFilterMsg.UserToggledHideTiny
                    |> App.step UserClickedUndo
                    |> App.model
                    |> .graphFilter
                    |> .hideTiny
                    |> Expect.equal True
        , test "assets toggle case-insensitively" <|
            \_ ->
                graph
                    |> filter (GraphFilterMsg.UserToggledAsset "USDT")
                    |> filter (GraphFilterMsg.UserToggledAsset "usdt")
                    |> App.model
                    |> .graphFilter
                    |> .excludedAssets
                    |> Expect.equal Set.empty
        , describe "highlighting from the search bars"
            [ test "the main search highlights a match on the graph and greys the rest" <|
                \_ ->
                    graph
                        |> typeInMainSearch "c"
                        |> Expect.all
                            [ lookOf "c" >> Expect.equal (Just NoHighlight)
                            , lookOf "a" >> Expect.equal (Just Dimmed)
                            ]
            , test "a main search query without a match on the graph greys nothing" <|
                \_ -> graph |> typeInMainSearch "zzz" |> lookOf "a" |> Expect.equal (Just NoHighlight)
            , test "with the main search's dropdown closed nothing is greyed" <|
                \_ ->
                    graph
                        |> App.mapModel (\m -> { m | search = Search.setQuery "c" m.search })
                        |> App.step NoOp
                        |> lookOf "a"
                        |> Expect.equal (Just NoHighlight)
            , test "Ctrl+F: a match greys the rest" <|
                \_ -> graph |> openCtrlF "c" |> lookOf "a" |> Expect.equal (Just Dimmed)
            , test "Ctrl+F: a query without a match greys nothing either" <|
                \_ -> graph |> openCtrlF "zzz" |> lookOf "a" |> Expect.equal (Just NoHighlight)
            , test "the main search finds an address by its note" <|
                \_ ->
                    graph
                        |> annotate "b" "Payout wallet"
                        |> typeInMainSearch "payout"
                        |> Expect.all
                            [ lookOf "b" >> Expect.equal (Just NoHighlight)
                            , lookOf "a" >> Expect.equal (Just Dimmed)
                            ]
            , test "Ctrl+F finds an address by its note" <|
                \_ ->
                    graph
                        |> annotate "b" "Payout wallet"
                        |> openCtrlF "payout"
                        |> Expect.all
                            [ lookOf "b" >> Expect.notEqual (Just Dimmed)
                            , lookOf "a" >> Expect.equal (Just Dimmed)
                            ]
            , test "an open Ctrl+F search wins over the main search" <|
                \_ ->
                    graph
                        |> openCtrlF "a"
                        |> typeInMainSearch "c"
                        |> Expect.all
                            [ lookOf "a" >> Expect.notEqual (Just Dimmed)
                            , lookOf "c" >> Expect.equal (Just Dimmed)
                            ]
            ]
        , describe "transactions hidden on arrival"
            [ test "a transaction the filters hide at once gets a notice" <|
                \_ ->
                    withTxFixture <|
                        \tx ->
                            tinyOnEverything
                                |> App.navigate (Route.txRoute { network = "btc", txHash = txHashOf tx })
                                |> answerTx tx
                                |> App.expectEffect "a hidden-by-filters notice" isHiddenNotice
            , test "with only the value filter on, the notice points to it" <|
                \_ ->
                    withTxFixture <|
                        \tx ->
                            tinyOnEverything
                                |> App.navigate (Route.txRoute { network = "btc", txHash = txHashOf tx })
                                |> answerTx tx
                                |> App.expectEffect "a notice pointing to the value filter"
                                    (\eff ->
                                        isHiddenNotice eff
                                            && (case eff of
                                                    Effect.Pathfinder.ShowNotificationEffect (Notification.Info data) ->
                                                        data.message == "Check the value filter."

                                                    _ ->
                                                        False
                                               )
                                    )
            , test "no notice without a filter" <|
                \_ ->
                    withTxFixture <|
                        \tx ->
                            App.init
                                |> App.navigate (Route.txRoute { network = "btc", txHash = txHashOf tx })
                                |> answerTx tx
                                |> App.expectNoEffect "a hidden-by-filters notice" isHiddenNotice
            , test "no notice when a filter is switched on" <|
                \_ ->
                    graph
                        |> filter GraphFilterMsg.UserToggledHideTiny
                        |> App.expectNoEffect "a hidden-by-filters notice" isHiddenNotice
            ]
        , describe "the overview map"
            [ test "is not drawn while the whole graph fits the screen" <|
                \_ -> graph |> App.html |> Query.findAll [ byTestId "gs-overview" ] |> Query.count (Expect.equal 0)
            , test "is drawn once part of the graph is off screen" <|
                \_ -> farGraph |> App.html |> Query.findAll [ byTestId "gs-overview" ] |> Query.count (Expect.equal 1)
            , test "a press on it moves the view there" <|
                \_ ->
                    farGraph
                        |> App.step (OverviewMsg (OverviewMsg.UserPressedOverview { x = 4000, y = 300 }))
                        |> App.model
                        |> .transform
                        |> Transform.getSettled
                        |> (\c -> ( c.x, c.y ))
                        |> Expect.equal ( 4000, 300 )
            , test "dragging follows the pointer until released" <|
                \_ ->
                    farGraph
                        |> App.steps
                            [ OverviewMsg (OverviewMsg.UserPressedOverview { x = 100, y = 0 })
                            , OverviewMsg (OverviewMsg.UserDraggedOverview { x = 200, y = 0 })
                            , OverviewMsg OverviewMsg.UserReleasedOverview
                            , OverviewMsg (OverviewMsg.UserDraggedOverview { x = 900, y = 0 })
                            ]
                        |> App.model
                        |> .transform
                        |> Transform.getSettled
                        |> .x
                        |> Expect.equal 200
            , test "hiding it leaves a button to bring it back" <|
                \_ ->
                    farGraph
                        |> App.step (OverviewMsg OverviewMsg.UserClickedHideOverview)
                        |> App.html
                        |> Expect.all
                            [ Query.findAll [ byTestId "gs-overview" ] >> Query.count (Expect.equal 0)
                            , Query.findAll [ byTestId "gs-overview-show" ] >> Query.count (Expect.equal 1)
                            ]
            , test "brought back, it stays even when the graph fits" <|
                \_ ->
                    graph
                        |> App.steps [ OverviewMsg OverviewMsg.UserClickedHideOverview, OverviewMsg OverviewMsg.UserClickedShowOverview ]
                        |> Expect.all
                            [ App.model >> .overview >> .visibility >> Expect.equal Overview.Shown
                            , App.html >> Query.findAll [ byTestId "gs-overview" ] >> Query.count (Expect.equal 1)
                            ]
            ]
        , describe "the filter UI"
            [ test "the toolbar button opens and closes the filter popover" <|
                \_ ->
                    graph
                        |> App.html
                        |> Query.find [ byTestId "gs-toolbar-filter" ]
                        |> Event.simulate Event.click
                        |> Event.expect (GraphFilterMsg GraphFilterMsg.UserClickedToggleFilter)
            , describe "the assets section"
                [ test "without transfers it says so" <|
                    \_ -> withAssets [] |> assetsSection |> Query.has [ Selector.text "No transfers on the graph yet" ]
                , test "with one asset there is nothing to choose: a sentence, no chip" <|
                    \_ ->
                        withAssets [ "eth" ]
                            |> assetsSection
                            |> Expect.all
                                [ Query.has [ byTestId "gs-filter-assets-only", Selector.text "Only ETH on the graph" ]
                                , Query.findAll [ byTestId "gs-filter-asset" ] >> Query.count (Expect.equal 0)
                                ]
                , test "a lone asset that is hidden keeps its chip, so it can be shown again" <|
                    \_ ->
                        withAssets [ "eth" ]
                            |> filter (GraphFilterMsg.UserToggledAsset "eth")
                            |> assetsSection
                            |> Query.findAll [ byTestId "gs-filter-asset" ]
                            |> Query.count (Expect.equal 1)
                , test "the last shown chip stays on: a click shakes it and shows a hint (round 02)" <|
                    \_ ->
                        withAssets [ "eth", "usdt" ]
                            |> filter (GraphFilterMsg.UserToggledAsset "eth")
                            |> Expect.all
                                [ assetsSection
                                    >> Query.find [ byTestId "gs-filter-asset", Selector.attribute (Html.Attributes.attribute "data-testkey" "USDT") ]
                                    >> Event.simulate Event.click
                                    >> Event.expect (GraphFilterMsg GraphFilterMsg.UserClickedLastAsset)
                                , assetsSection >> Query.findAll [ byTestId "gs-filter-assets-last" ] >> Query.count (Expect.equal 0)
                                , filter GraphFilterMsg.UserClickedLastAsset
                                    >> Expect.all
                                        [ assetsSection >> Query.has [ byTestId "gs-filter-assets-last", Selector.text "At least one asset stays shown" ]
                                        , App.model >> .graphFilter >> .excludedAssets >> Set.toList >> Expect.equal [ "eth" ]
                                        ]
                                , filter GraphFilterMsg.UserClickedLastAsset
                                    >> filter (GraphFilterMsg.UserToggledAsset "eth")
                                    >> assetsSection
                                    >> Query.findAll [ byTestId "gs-filter-assets-last" ]
                                    >> Query.count (Expect.equal 0)
                                ]
                , test "with several assets, a chip each" <|
                    \_ ->
                        withAssets [ "eth", "usdt" ]
                            |> assetsSection
                            |> Query.findAll [ byTestId "gs-filter-asset" ]
                            |> Query.count (Expect.equal 2)
                ]
            , test "toggling opens the popover, toggling again closes it" <|
                \_ ->
                    graph
                        |> filter GraphFilterMsg.UserClickedToggleFilter
                        |> Expect.all
                            [ openHovercard >> Expect.equal (Just Filter)
                            , filter GraphFilterMsg.UserClickedToggleFilter >> openHovercard >> Expect.equal Nothing
                            ]
            , test "the close button closes it and the limit editor" <|
                \_ ->
                    graph
                        |> filter GraphFilterMsg.UserClickedToggleFilter
                        |> filter GraphFilterMsg.UserClickedChangeLimit
                        |> filter GraphFilterMsg.UserClickedCloseFilter
                        |> Expect.all
                            [ openHovercard >> Expect.equal Nothing
                            , App.model >> .graphFilter >> .editingLimit >> Expect.equal False
                            ]
            , test "Escape closes it first and leaves the selection alone" <|
                \_ ->
                    let
                        opened =
                            graph
                                |> App.mapModel (s_selection (SelectedAddress (addr "c")))
                                |> filter GraphFilterMsg.UserClickedToggleFilter
                                |> filter GraphFilterMsg.UserClickedChangeLimit
                    in
                    opened
                        |> App.step UserReleasedEscape
                        |> Expect.all
                            [ openHovercard >> Expect.equal Nothing
                            , App.model >> .graphFilter >> .editingLimit >> Expect.equal False
                            , App.model >> .selection >> Expect.equal (SelectedAddress (addr "c"))
                            ]
            , test "no badge and no status row while no filter is on" <|
                \_ ->
                    graph
                        |> App.html
                        |> Expect.all
                            [ Query.findAll [ byTestId "gs-filter-count" ] >> Query.count (Expect.equal 0)
                            , Query.findAll [ byTestId "gs-filter-status" ] >> Query.count (Expect.equal 0)
                            ]
            , test "the badge counts the active filters" <|
                \_ ->
                    graph
                        |> filter GraphFilterMsg.UserToggledHideTiny
                        |> filter (GraphFilterMsg.UserToggledAsset "eth")
                        |> App.html
                        |> Query.find [ byTestId "gs-filter-count" ]
                        |> Query.has [ Selector.text "2" ]
            , test "the status row says how many edges are hidden, one chip per filter" <|
                \_ ->
                    graph
                        |> filter GraphFilterMsg.UserToggledHideTiny
                        |> App.html
                        |> Query.find [ byTestId "gs-filter-status" ]
                        |> Expect.all
                            [ Query.find [ byTestId "gs-filter-summary" ] >> Query.has [ Selector.text "1 edge hidden" ]
                            , Query.findAll [ byTestId "gs-filter-chip" ] >> Query.count (Expect.equal 1)
                            ]
            , test "a chip's x removes that filter" <|
                \_ ->
                    graph
                        |> filter (GraphFilterMsg.UserToggledAsset "eth")
                        |> App.html
                        |> Query.find [ byTestId "gs-filter-chip-remove" ]
                        |> Event.simulate Event.click
                        |> Event.expect (GraphFilterMsg GraphFilterMsg.UserClickedClearAssets)
            , test "a picked day shows as a time chip" <|
                \_ ->
                    graph
                        |> filter (GraphFilterMsg.UserChangedDay "1970-01-11")
                        |> App.html
                        |> Query.findAll [ byTestId "gs-filter-chip" ]
                        |> Query.count (Expect.equal 1)
            , test "clearing the assets brings every asset back" <|
                \_ ->
                    graph
                        |> filter (GraphFilterMsg.UserToggledAsset "eth")
                        |> filter (GraphFilterMsg.UserToggledAsset "usdt")
                        |> filter GraphFilterMsg.UserClickedClearAssets
                        |> expectAddressNodes 4
            , describe "the activity strip"
                [ test "a bar's tooltip has its date and number of transfers, an empty day says so" <|
                    \_ ->
                        graph
                            |> popover
                            |> Query.find [ byTestId "gs-filter-strip" ]
                            |> Expect.all
                                [ tipTexts >> Query.count (Expect.equal 11)
                                , Query.has [ Selector.text "11 Jan 1970", Selector.text "1 transfer" ]
                                , Query.has [ Selector.text "12 Jan 1970", Selector.text "No transfers" ]
                                , Query.hasNot [ Selector.text "USD" ]
                                ]
                , test "no browser tooltips on the bars" <|
                    \_ ->
                        graph
                            |> popover
                            |> Query.findAll [ byTestId "gs-filter-strip-bar", Selector.attribute (Html.Attributes.attribute "title" "") ]
                            |> Query.count (Expect.equal 0)
                , test "no tooltips while a period is dragged" <|
                    \_ ->
                        graph
                            |> filter (GraphFilterMsg.UserPressedStrip [] { left = 0, zones = [] } (dayPoint 10))
                            |> popover
                            |> tipTexts
                            |> Query.count (Expect.equal 0)
                , test "the first and last date sit under the strip's ends, with the year" <|
                    \_ ->
                        graph
                            |> popover
                            |> Expect.all
                                [ Query.find [ byTestId "gs-filter-strip-first" ] >> Query.has [ Selector.text "11 Jan 1970" ]
                                , Query.find [ byTestId "gs-filter-strip-last" ] >> Query.has [ Selector.text "21 Jan 1970" ]
                                ]
                , test "a short case without folds uses the whole width: its first and last bar sit at the strip's ends" <|
                    \_ ->
                        -- days 10 to 13: four slots of 316 / 4 = 79 px, bars
                        -- 24 px wide (the cap), the last one ending at 79 - 1
                        transfersOn [ 10, 13 ]
                            |> popover
                            |> Query.findAll [ byTestId "gs-filter-strip-fill" ]
                            |> Expect.all
                                [ Query.count (Expect.equal 2)
                                , Query.first >> Query.has [ Selector.style "left" "0px", Selector.style "width" "24px" ]
                                , Query.index 1 >> Query.has [ Selector.style "left" "54px", Selector.style "width" "24px" ]
                                ]
                , test "a press beside the bars of a short case starts at the strip's first edge" <|
                    \_ ->
                        transfersOn [ 10, 12 ]
                            |> popover
                            |> Query.find [ byTestId "gs-filter-strip-catcher" ]
                            |> Event.simulate (Event.custom "mousedown" (Json.Encode.object [ ( "clientX", Json.Encode.float 0 ), ( "offsetX", Json.Encode.float 0 ) ]))
                            |> Event.toResult
                            |> Result.map
                                (\m ->
                                    case m of
                                        GraphFilterMsg (GraphFilterMsg.UserPressedStrip _ _ point) ->
                                            Just (Time.posixToMillis point.edge)

                                        _ ->
                                            Nothing
                                )
                            |> Expect.equal (Ok (Just (day 10 * 1000)))
                , test "the halves of an empty day snap to its edges and click its nearest bar" <|
                    \_ ->
                        -- transfers on days 10 and 14: slot 1 is day 11, empty
                        let
                            half i =
                                transfersOn [ 10, 14 ]
                                    |> popover
                                    |> Query.findAll [ byTestId "gs-filter-strip-bar" ]
                                    |> Query.index 1
                                    |> Query.children []
                                    |> Query.index i
                                    |> Event.simulate Event.mouseEnter
                                    |> Event.toResult
                                    |> Result.map
                                        (\m ->
                                            case m of
                                                GraphFilterMsg (GraphFilterMsg.UserEnteredStrip point) ->
                                                    [ point.nearest |> Maybe.map (.from >> Time.posixToMillis), Just (Time.posixToMillis point.edge) ]

                                                _ ->
                                                    []
                                        )
                        in
                        Expect.all
                            [ \_ -> half -2 |> Expect.equal (Ok [ Just (day 10 * 1000), Just (day 11 * 1000) ])
                            , \_ -> half -1 |> Expect.equal (Ok [ Just (day 10 * 1000), Just (day 12 * 1000) ])
                            ]
                            ()
                , test "hovering an empty day outlines the bar a click would pick" <|
                    \_ ->
                        transfersOn [ 10, 14 ]
                            |> filter (GraphFilterMsg.UserEnteredStrip (dayPoint 10))
                            |> popover
                            |> Query.findAll [ byTestId "gs-filter-strip-target" ]
                            |> Query.count (Expect.equal 1)
                , test "the picked range has a blue line at each end, also while dragging" <|
                    \_ ->
                        Expect.all
                            [ popover >> Query.findAll [ byTestId "gs-filter-strip-range" ] >> Query.count (Expect.equal 0)
                            , filter (GraphFilterMsg.UserChangedDay "1970-01-11") >> popover >> Query.findAll [ byTestId "gs-filter-strip-range" ] >> Query.count (Expect.equal 1)
                            , filter (GraphFilterMsg.UserPressedStrip [] { left = 0, zones = [] } (dayPoint 10))
                                >> filter (GraphFilterMsg.UserEnteredStrip (dayPoint 12))
                                >> popover
                                >> Query.findAll [ byTestId "gs-filter-strip-range" ]
                                >> Query.count (Expect.equal 1)
                            ]
                            graph
                , test "the hint: drag to pick a period, click a day with one day, click to clear with a range" <|
                    \_ ->
                        Expect.all
                            [ popover >> Query.has [ Selector.text "drag to pick a period" ]
                            , filter (GraphFilterMsg.UserChangedDay "1970-01-11") >> popover >> Query.has [ Selector.text "click a day" ]
                            , filter (GraphFilterMsg.UserChangedFrom "1970-01-11") >> filter (GraphFilterMsg.UserChangedUntil "1970-01-21") >> popover >> Query.has [ Selector.text "click to clear" ]
                            ]
                            graph
                , test "bars at their widest: the shortest fold opens until the strip is full" <|
                    \_ ->
                        -- three 39-day pauses: folded, four bars would leave the
                        -- strip half empty; one fold open fills it with day bars
                        transfersOn [ 0, 40, 80, 120 ]
                            |> popover
                            |> Query.findAll [ byTestId "gs-filter-strip-gap" ]
                            |> Query.count (Expect.equal 2)
                , test "folds stay when the days would not fit in day bars" <|
                    \_ -> transfersOn [ 0, 200, 400, 600 ] |> gapCount
                , test "a fold's tooltip is only its length" <|
                    \_ ->
                        bursts
                            |> popover
                            |> Query.findAll [ byTestId "gs-filter-strip-gap" ]
                            |> Query.first
                            |> Query.find [ byTestId "gs-filter-strip-tip" ]
                            |> Query.has [ Selector.text "7 months" ]
                , test "each fold dates the first day after it, dropping a date that would overlap" <|
                    \_ ->
                        bursts
                            |> popover
                            |> Query.find [ byTestId "gs-filter-strip-dates" ]
                            |> Expect.all
                                [ Query.has [ Selector.text "Jul 1970" ]
                                , Query.hasNot [ Selector.text "Feb 1971" ]
                                ]
                ]
            ]
        ]
