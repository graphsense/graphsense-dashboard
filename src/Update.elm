module Update exposing (update, updateByPluginOutMsg, updateByUrl)

import Api
import Api.Data
import Basics.Extra exposing (flip)
import Browser
import Browser.Dom
import Components.InfiniteTable as InfiniteTable
import Components.Table as Table
import Config.Update exposing (Config)
import Config.View
import Dict exposing (Dict)
import Effect.Api
import Effect.Locale as Locale
import Encode.Pathfinder as Pathfinder
import Hovercard
import Http exposing (Error(..))
import Init.Pathfinder
import Init.Pathfinder.Id as Id
import Init.Pathfinder.Table.TagsTable as TagsTable
import Init.Search as Search
import Json.Decode
import Json.Encode exposing (Value)
import List.Extra
import Log
import Maybe.Extra
import Model exposing (..)
import Model.Address as Address
import Model.Dialog as Dialog
import Model.Graph.Coords exposing (BBox)
import Model.Locale as Locale
import Model.NetworkCapabilities as NetworkCapabilities
import Model.Notification as Notification exposing (Notification)
import Model.Pathfinder
import Model.Pathfinder.Error exposing (Error(..))
import Model.Pathfinder.Id as PathfinderId
import Model.Search as Search
import Model.Statusbar as Statusbar
import Msg.ExportDialog as ExportDialog
import Msg.Locale as LocaleMsg
import Msg.Pathfinder as Pathfinder
import Msg.Search as Search
import Plugin.Msg as Plugin
import Plugin.Update as Plugin
import PluginInterface.Msg as PluginInterface
import Ports
import Process
import RecordSetter exposing (..)
import RemoteData as RD
import Result.Extra
import Route
import Route.Pathfinder
import Task
import Time
import Tuple exposing (..)
import Update.Dialog as Dialog
import Update.Locale as Locale
import Update.Notification as Notification
import Update.Pathfinder as Pathfinder
import Update.Pathfinder.AddTagDialog as AddTagDialog
import Update.Pathfinder.ExportDialog as ExportDialog
import Update.Search as Search
import Update.Statusbar as Statusbar
import Url exposing (Url)
import Util exposing (and, n)
import Util.Data
import Util.Http exposing (Headers)
import Util.ThemedSelectBox as TSelectBox
import View.Locale as Locale
import View.Pathfinder.ActorDialog as ActorDialog
import View.Pathfinder.Legend exposing (legendView)
import View.Pathfinder.ShortcutsDialog as ShortcutsDialog


setConcepts : List Api.Data.Concept -> Model t -> Model t
setConcepts concepts model =
    { model
        | config =
            model.config
                |> s_allConcepts concepts
    }


setAbuseConcepts : List Api.Data.Concept -> Model t -> Model t
setAbuseConcepts concepts model =
    { model
        | config =
            model.config
                |> s_abuseConcepts concepts
    }


delay : Float -> msg -> Cmd msg
delay time msg =
    -- create a task that sleeps for `time`
    Process.sleep time
        |> -- once the sleep is over, ignore its output (using `always`)
           -- and then we create a new task that simply returns a success, and the msg
           Task.map (always <| msg)
        |> -- finally, we ask Elm to perform the Task, which
           -- takes the result of the above task and
           -- returns it to our update function
           Task.perform identity


maxApiRetries : Int
maxApiRetries =
    3


{-| Delay in milliseconds before the Nth retry attempt (1-indexed).

Current strategy: exponential backoff with base 500 ms and factor 3
(500, 1500, 4500 ms). Swap this body to change the backoff curve
(linear, fibonacci, jittered, capped, …) without touching callers.

-}
apiRetryDelayMs : Int -> Float
apiRetryDelayMs attempt =
    500 * (3 ^ toFloat (attempt - 1))


{-| Shown once per outage of the lite blockchains (BrowserGotResponseWithHeaders).
-}
liteUnavailableNotice : Notification
liteUnavailableNotice =
    Notification.infoDefault "lite-unavailable-message"
        |> Notification.map (\data -> { data | title = Just "lite-unavailable-title" })


{-| An answer the API always completes with the lite blockchains' part
(/stats, /capabilities, /search): unless it names the lite service in
x-ikn-backends-declined, the lite blockchains answered.
-}
isMergedAnswer : Msg -> Bool
isMergedAnswer msg =
    case msg of
        BrowserGotStatistics _ ->
            True

        BrowserGotCapabilities _ ->
            True

        SearchMsg (Search.BrowserGotSearchResult _ _) ->
            True

        PathfinderMsg (Pathfinder.SearchMsg (Search.BrowserGotSearchResult _ _)) ->
            True

        _ ->
            False


isTransientHttpError : Http.Error -> Bool
isTransientHttpError err =
    case err of
        NetworkError ->
            True

        Timeout ->
            True

        BadStatus s ->
            s == 502 || s == 503 || s == 504

        _ ->
            False


update : Config -> Msg -> Model key -> ( Model key, List Effect )
update uc msg model =
    updateHelp uc msg model
        |> Tuple.mapFirst resetDialogDragWhenClosed


{-| A dialog opens at its default placement, wherever the previous one was
dragged to. Resetting here, rather than at each of the many places that close
a dialog, keeps that true however the dialog went away.
-}
resetDialogDragWhenClosed : Model key -> Model key
resetDialogDragWhenClosed model =
    case ( model.dialog, model.dialogDrag == Dialog.initDrag ) of
        ( Nothing, False ) ->
            { model | dialogDrag = Dialog.initDrag }

        _ ->
            model


updateHelp : Config -> Msg -> Model key -> ( Model key, List Effect )
updateHelp uc msg model =
    case Log.log "msg" msg of
        NoOp ->
            n model

        UserClosesNavbarSubMenu ->
            n { model | navbarSubMenu = Nothing }

        UserToggledNavbarSubMenu t ->
            n
                { model
                    | navbarSubMenu =
                        case model.navbarSubMenu of
                            Just _ ->
                                Nothing

                            Nothing ->
                                Just { type_ = t }
                }

        UserRequestsUrl request ->
            case request of
                Browser.Internal url ->
                    ( model |> s_navbarSubMenu Nothing
                    , Url.toString url
                        |> NavPushUrlEffect
                        |> List.singleton
                    )

                Browser.External url ->
                    ( model |> s_navbarSubMenu Nothing
                    , NavLoadEffect url
                        |> List.singleton
                    )

        BrowserChangedUrl url ->
            updateByUrl uc url model

        RuntimePostponedUpdateByUrl url ->
            updateByUrl uc url model

        BrowserGotStatistics stats ->
            let
                ( newPluginsState, outMsg, cmd ) =
                    PluginInterface.CoreGotStatsUpdate stats
                        |> Plugin.updateByCoreMsg uc model.plugins

                tokenCurrencyEffects =
                    stats.currencies
                        |> List.map .name
                        -- a failed list stored nothing, so it is re-asked on every /stats answer
                        |> List.filter (\currency -> not (Dict.member currency model.supportedTokens))
                        |> List.map
                            (\currency ->
                                Effect.Api.ListSupportedTokensEffect currency (BrowserGotSupportedTokens currency)
                                    |> ApiEffect
                            )
            in
            n
                { model
                    | stats = RD.Success stats
                    , config = model.config |> s_networks stats.currencies
                    , statusbar = Statusbar.updateLastBlocks stats model.statusbar
                    , search =
                        model.search
                            |> s_searchType
                                (Search.initSearchAddressAndTxs Nothing)
                    , plugins = newPluginsState
                }
                |> Tuple.mapSecond (\effects -> PluginEffect cmd :: (tokenCurrencyEffects ++ effects))
                |> updateByPluginOutMsg uc outMsg

        BrowserGotCapabilities capabilities ->
            let
                networkCapabilities =
                    NetworkCapabilities.fromApi capabilities

                pathfinder =
                    model.pathfinder
            in
            n
                { model
                    | capabilities = RD.Success networkCapabilities
                    , pathfinder = { pathfinder | networkCapabilities = networkCapabilities }
                }

        -- Plugin handling
        BrowserGotEntityTaxonomy concepts ->
            setConcepts concepts model
                |> n

        BrowserGotAbuseTaxonomy concepts ->
            setAbuseConcepts concepts model
                |> n

        BrowserGotSupportedTokens currency configs ->
            let
                locale =
                    Locale.setSupportedTokens configs currency model.config.locale
            in
            { model
                | supportedTokens = Dict.insert currency configs model.supportedTokens
                , config =
                    model.config
                        |> s_locale locale
            }
                |> n

        BrowserGotUserInfo userInfo ->
            let
                ( plugins, outMsg, cmd ) =
                    Plugin.updateByUserInfo
                        { username = userInfo.username
                        , expiration = userInfo.expiration
                        , hasEmail = userInfo.hasEmail
                        }
                        model.plugins
            in
            ( { model
                | plugins = plugins
                , user =
                    model.user
                        |> s_auth
                            (case model.user.auth of
                                Authorized auth ->
                                    Authorized
                                        { auth
                                            | expiration = userInfo.expiration
                                            , username = userInfo.username
                                        }

                                _ ->
                                    model.user.auth
                            )
              }
            , [ PluginEffect cmd ]
            )
                |> updateByPluginOutMsg uc outMsg

        BrowserCancelledRequest statusbarToken ->
            n
                { model
                    | statusbar = Statusbar.update statusbarToken Nothing model.statusbar
                }

        BrowserRetryApiEffect key effect attempt ->
            case Dict.get key model.statusbar.retries of
                Just stored ->
                    if stored == attempt then
                        ( model, [ ApiEffect effect ] )

                    else
                        n model

                Nothing ->
                    n model

        BrowserGotResponseWithHeaders statusbarToken result ->
            let
                -- The lite blockchains did not answer: the API left them out
                -- of a merged answer (/stats, /capabilities, /search, twins)
                -- and named the lite service in x-ikn-backends-declined, or
                -- answered a request on a lite blockchain 503. The core
                -- blockchains still work, so this is one notice, not an error
                -- per request, and the 503 is not retried: it will not heal
                -- within the retry delays.
                liteDeclined =
                    case result of
                        Ok ( headers, _ ) ->
                            Dict.member "x-ikn-backends-declined" headers

                        Err ( Http.BadStatus 503, headers, _ ) ->
                            Dict.get "x-served-by" headers == Just "external-backend"

                        _ ->
                            False

                -- the lite blockchains answered again: a request on one of
                -- them, or a merged answer without the declined header. A
                -- later outage then gets its notice again.
                liteAnswered =
                    case result of
                        Ok ( headers, answer ) ->
                            Dict.get "x-served-by" headers
                                == Just "external-backend"
                                || isMergedAnswer answer

                        _ ->
                            False

                liteUnavailable =
                    liteDeclined || (model.config.liteUnavailable && not liteAnswered)

                retryPlan =
                    case ( statusbarToken, result ) of
                        ( Just key, Err ( err, _, eff ) ) ->
                            if isTransientHttpError err && not liteDeclined then
                                let
                                    current =
                                        Dict.get key model.statusbar.retries
                                            |> Maybe.withDefault 0

                                    next =
                                        current + 1
                                in
                                if next <= maxApiRetries then
                                    Just
                                        { key = key
                                        , effect = eff
                                        , attempt = next
                                        , delayMs = apiRetryDelayMs next
                                        }

                                else
                                    Nothing

                            else
                                Nothing

                        _ ->
                            Nothing

                notFound token =
                    Statusbar.getMessage token model.statusbar
                        |> Maybe.andThen
                            (\( key, v ) ->
                                if key == Statusbar.loadingAddressKey || key == Statusbar.loadingAddressEntityKey || key == Statusbar.loadingTransactionKey then
                                    List.Extra.getAt 0 v
                                        |> Maybe.map
                                            (\thing ->
                                                let
                                                    notFoundError =
                                                        if key == Statusbar.loadingTransactionKey then
                                                            Dialog.txNotFoundError

                                                        else
                                                            Dialog.addressNotFoundError
                                                in
                                                UserClosesDialog
                                                    |> notFoundError thing model.dialog
                                            )

                                else
                                    Nothing
                            )

                -- a swap/bridge leg the API cannot reconstruct (D-27): the
                -- walk just ends, it is no "transaction not found" error
                isUnreconstructableLeg =
                    case result of
                        Err ( Http.BadStatus 404, _, Effect.Api.GetConversionLegEffect _ _ ) ->
                            True

                        _ ->
                            False

                newDialog =
                    if isUnreconstructableLeg then
                        model.dialog

                    else
                        case result of
                            Err ( Http.BadStatus 401, _, Effect.Api.GetMeEffect _ ) ->
                                model.dialog

                            Err ( Http.BadStatus 401, _, _ ) ->
                                UserClosesDialog
                                    |> Dialog.generalError
                                        { title = "Session expired"
                                        , message = "popup-session-expired-info"
                                        , variables = []
                                        }
                                    |> Just

                            Err e ->
                                statusbarToken
                                    |> Maybe.andThen
                                        (\token ->
                                            case e of
                                                ( Http.BadStatus 404, _, _ ) ->
                                                    notFound token

                                                ( Http.BadStatus 400, _, _ ) ->
                                                    notFound token

                                                -- a currency the account (or the lite-networks switch) has opted out of
                                                ( Http.BadStatus 403, _, _ ) ->
                                                    notFound token

                                                _ ->
                                                    model.dialog
                                        )
                                    |> Maybe.Extra.orElse model.dialog

                            _ ->
                                model.dialog

                isErrorDialogShown =
                    case newDialog of
                        Just (Dialog.Error _) ->
                            True

                        _ ->
                            False

                isNonCriticalApiError =
                    case result of
                        Err ( _, _, Effect.Api.ListSupportedTokensEffect _ _ ) ->
                            True

                        Err ( _, _, Effect.Api.GetMeEffect _ ) ->
                            True

                        -- a backend without the endpoint answers 404; every
                        -- network is then fully enabled
                        Err ( _, _, Effect.Api.GetCapabilitiesEffect _ ) ->
                            True

                        -- a 501 here is the backend declining to resolve this
                        -- tx's conversions: render "no conversions", not an error
                        Err ( Http.BadStatus 501, _, Effect.Api.GetConversionEffect _ _ ) ->
                            True

                        _ ->
                            isUnreconstructableLeg

                ( notifications, notificationEffects ) =
                    if liteDeclined then
                        if model.config.liteUnavailable then
                            n model.notifications

                        else
                            Notification.add liteUnavailableNotice model.notifications

                    else
                        otherNotifications

                otherNotifications =
                    case ( isErrorDialogShown, isNonCriticalApiError, result ) of
                        ( False, False, Err ( httpErr, _, _ ) ) ->
                            case httpErr of
                                Http.BadStatus 429 ->
                                    Notification.add
                                        (apiRateExceededError model.config.locale model.user.auth)
                                        model.notifications

                                _ ->
                                    Notification.addHttpError model.notifications Nothing httpErr

                        _ ->
                            n model.notifications

                -- no answer from /capabilities (404 on older backends): stop
                -- holding routes, every network is fully enabled
                capabilitiesAfterError =
                    case result of
                        Err ( err, _, Effect.Api.GetCapabilitiesEffect _ ) ->
                            RD.Failure err

                        _ ->
                            model.capabilities

                -- /stats failed for good (the retries above ran out, or the
                -- error is not transient): without this the statistics stay
                -- Loading forever, and so would an opened graph that waits for
                -- them; it then proceeds with every network counted as served
                statsAfterError =
                    case result of
                        Err ( err, _, Effect.Api.GetStatisticsEffect _ ) ->
                            RD.Failure err

                        _ ->
                            model.stats

                dialogAfterError =
                    case result of
                        -- the export failed: the dialog stays open for another try
                        Err ( _, _, Effect.Api.ConvertGraphToGraphMLEffect _ _ ) ->
                            case newDialog of
                                Just (Dialog.Export conf) ->
                                    Just (Dialog.Export { conf | exporting = False })

                                _ ->
                                    newDialog

                        Err ( _, _, Effect.Api.GetAddressTagsEffect _ _ ) ->
                            case newDialog of
                                Just (Dialog.TagsList conf) ->
                                    Just (Dialog.TagsList { conf | addressTagsTable = InfiniteTable.updateTable (\t -> t |> s_loading False) conf.addressTagsTable })

                                _ ->
                                    newDialog

                        Err ( _, _, Effect.Api.GetEntityAddressTagsEffect _ _ ) ->
                            case newDialog of
                                Just (Dialog.TagsList conf) ->
                                    case conf.clusterTagsState of
                                        Dialog.ClusterTagsLoaded tbl ->
                                            Just (Dialog.TagsList { conf | clusterTagsState = Dialog.ClusterTagsLoaded (InfiniteTable.updateTable (\t -> t |> s_loading False) tbl) })

                                        _ ->
                                            newDialog

                                _ ->
                                    newDialog

                        _ ->
                            newDialog
            in
            case retryPlan of
                Just plan ->
                    let
                        warningValues =
                            Statusbar.getMessage plan.key model.statusbar
                                |> Maybe.map
                                    (\( innerKey, innerValues ) ->
                                        [ String.fromInt plan.attempt
                                        , String.fromInt maxApiRetries
                                        , innerKey
                                        ]
                                            ++ innerValues
                                    )
                                |> Maybe.withDefault
                                    [ String.fromInt plan.attempt
                                    , String.fromInt maxApiRetries
                                    , ""
                                    ]

                        newStatusbar =
                            model.statusbar
                                |> Statusbar.setRetry plan.key plan.attempt
                                |> (\sb -> Statusbar.add sb Statusbar.retryWarningKey warningValues Nothing)
                    in
                    ( { model | statusbar = newStatusbar }
                    , [ delay plan.delayMs (BrowserRetryApiEffect plan.key plan.effect plan.attempt)
                            |> CmdEffect
                      ]
                    )

                Nothing ->
                    { model
                        | statusbar =
                            case statusbarToken of
                                Just t ->
                                    Statusbar.update
                                        t
                                        (case result of
                                            Err ( Http.BadStatus 401, _, _ ) ->
                                                Nothing

                                            Err ( err, _, _ ) ->
                                                if isUnreconstructableLeg then
                                                    Nothing

                                                else
                                                    Just err

                                            Ok _ ->
                                                Nothing
                                        )
                                        model.statusbar

                                Nothing ->
                                    if isNonCriticalApiError then
                                        model.statusbar

                                    else
                                        case result of
                                            Err ( Http.BadStatus 429, _, _ ) ->
                                                Just (Http.BadStatus 429)
                                                    |> Statusbar.add model.statusbar "search" []

                                            _ ->
                                                model.statusbar
                        , dialog = dialogAfterError
                        , notifications = notifications
                        , capabilities = capabilitiesAfterError
                        , stats = statsAfterError
                        , config =
                            let
                                c =
                                    model.config
                            in
                            { c | liteUnavailable = liteUnavailable }
                    }
                        |> handleResponse
                            uc
                            result
                        |> mapSecond ((++) (List.map NotificationEffect notificationEffects))
                        |> (case result of
                                Err ( _, _, Effect.Api.SearchEffect { query } _ ) ->
                                    -- a term of a multi-identifier paste whose
                                    -- request failed for good would otherwise
                                    -- keep the paste pending forever
                                    Search.BrowserGotMultiSearchError query
                                        |> Pathfinder.SearchMsg
                                        |> PathfinderMsg
                                        |> update uc
                                        |> and

                                _ ->
                                    identity
                           )

        UserClosesDialog ->
            case model.dialog of
                Just (Dialog.Error _) ->
                    n { model | dialog = Nothing }

                Just (Dialog.TagsList _) ->
                    n
                        { model
                            | dialog = Nothing
                            , navbarSubMenu = Nothing
                        }

                _ ->
                    n { model | dialog = Nothing }

        UserClickedShowActorTags actorId actorLabel ->
            let
                ( table, eff ) =
                    TagsTable.init "actorTagsTable"
                        |> InfiniteTable.loadFirstPage (actorTagsInfiniteTableConfig actorId)
            in
            ( { model
                | dialog =
                    { actorId = actorId
                    , actorLabel = actorLabel
                    , table = table
                    , limitReached = False
                    , closeMsg = UserClosesDialog
                    }
                        |> Dialog.ActorTags
                        |> Just
              }
            , List.map ApiEffect eff
            )

        BrowserGotActorTagsForDialog actorId tags ->
            case model.dialog of
                Just (Dialog.ActorTags config) ->
                    if config.actorId == actorId then
                        let
                            -- no further page once the limit is reached; the
                            -- list says it shows only the first ones when
                            -- there were more
                            room =
                                Dialog.actorTagsLimit - List.length (InfiniteTable.getCurrentData config.table)

                            limitReached =
                                List.length tags.addressTags
                                    > room
                                    || (List.length tags.addressTags == room && tags.nextPage /= Nothing)

                            ( tbl, cmd, eff ) =
                                InfiniteTable.appendData
                                    (actorTagsInfiniteTableConfig actorId)
                                    addressTagsFilter
                                    (if limitReached then
                                        Nothing

                                     else
                                        tags.nextPage
                                    )
                                    (List.take room tags.addressTags)
                                    config.table
                        in
                        ( { model | dialog = Just (Dialog.ActorTags { config | table = tbl, limitReached = config.limitReached || limitReached }) }
                        , CmdEffect (Cmd.map ActorTagsDialogTableMsg cmd) :: List.map ApiEffect eff
                        )

                    else
                        -- a late page for a dialog that was closed or replaced
                        n model

                _ ->
                    n model

        ActorTagsDialogTableMsg imsg ->
            case model.dialog of
                Just (Dialog.ActorTags config) ->
                    let
                        ( tbl, cmd, eff ) =
                            InfiniteTable.update (actorTagsInfiniteTableConfig config.actorId) imsg config.table
                    in
                    ( { model | dialog = Just (Dialog.ActorTags { config | table = tbl }) }
                    , CmdEffect (Cmd.map ActorTagsDialogTableMsg cmd) :: List.map ApiEffect eff
                    )

                _ ->
                    n model

        UserClickedActorTagAddress network address ->
            -- the address route adds the address to the graph
            ( { model | dialog = Nothing }
            , Route.Pathfinder.addressRoute { network = String.toLower network, address = address }
                |> Route.pathfinderRoute
                |> Route.toUrl
                |> NavPushUrlEffect
                |> List.singleton
            )

        TagsListDialogAddressTableMsg imsg ->
            case model.dialog of
                Just (Dialog.TagsList config) ->
                    let
                        ( tbl, cmd, eff ) =
                            InfiniteTable.update (addressTagsInfiniteTableConfig config.id) imsg config.addressTagsTable
                    in
                    ( { model | dialog = Just (Dialog.TagsList { config | addressTagsTable = tbl }) }
                    , CmdEffect (Cmd.map TagsListDialogAddressTableMsg cmd) :: List.map ApiEffect eff
                    )

                _ ->
                    n model

        TagsListDialogClusterTableMsg imsg ->
            case model.dialog of
                Just (Dialog.TagsList config) ->
                    case config.clusterTagsState of
                        Dialog.ClusterTagsLoaded tbl ->
                            let
                                ( newTbl, cmd, eff ) =
                                    InfiniteTable.update (clusterTagsInfiniteTableConfig config.id model.pathfinder) imsg tbl
                            in
                            ( { model | dialog = Just (Dialog.TagsList { config | clusterTagsState = Dialog.ClusterTagsLoaded newTbl }) }
                            , CmdEffect (Cmd.map TagsListDialogClusterTableMsg cmd) :: List.map ApiEffect eff
                            )

                        _ ->
                            n model

                _ ->
                    n model

        UserClickedTagsDialogTab tab ->
            case model.dialog of
                Just (Dialog.TagsList config) ->
                    case ( tab, config.clusterTagsState ) of
                        ( Dialog.ClusterTagsTab, Dialog.ClusterTagsNotLoaded ) ->
                            ( { model
                                | dialog =
                                    Just
                                        (Dialog.TagsList
                                            { config
                                                | activeTab = tab
                                                , clusterTagsState = Dialog.ClusterTagsLoading
                                            }
                                        )
                              }
                            , fetchClusterTagsEffect config.id model.pathfinder
                            )

                        ( Dialog.ClusterTagsTab, Dialog.ClusterTagsLoaded tbl ) ->
                            let
                                conf =
                                    clusterTagsInfiniteTableConfig config.id model.pathfinder

                                ( newTbl, eff ) =
                                    InfiniteTable.gotoFirstPage conf tbl
                            in
                            ( { model
                                | dialog =
                                    Just
                                        (Dialog.TagsList
                                            { config
                                                | activeTab = tab
                                                , clusterTagsState = Dialog.ClusterTagsLoaded newTbl
                                            }
                                        )
                              }
                            , List.map ApiEffect eff
                            )

                        _ ->
                            n { model | dialog = Just (Dialog.TagsList { config | activeTab = tab }) }

                _ ->
                    n model

        UserClickedUserIcon id ->
            if model.user.hovercard == Nothing then
                let
                    ( hovercard, cmd ) =
                        Hovercard.init id
                in
                ( { model
                    | user =
                        model.user
                            |> s_hovercard (Just hovercard)
                  }
                , Cmd.map UserHovercardMsg cmd
                    |> CmdEffect
                    |> List.singleton
                )

            else
                n { model | user = model.user |> s_hovercard Nothing }

        UserHovercardMsg hm ->
            model.user.hovercard
                |> Maybe.map
                    (\hovercard ->
                        let
                            ( hovercard_, cmd ) =
                                Hovercard.update hm hovercard
                        in
                        ( { model
                            | user =
                                model.user
                                    |> s_hovercard (Just hovercard_)
                          }
                        , Cmd.map UserHovercardMsg cmd
                            |> CmdEffect
                            |> List.singleton
                        )
                    )
                |> Maybe.withDefault (n model)

        UserSwitchesLocale loc ->
            switchLocale loc model

        UserSelectedThemeMode mode ->
            let
                newModel =
                    { model | config = Config.View.setThemeMode mode model.config }
            in
            ( newModel, [ saveUserSettings newModel ] )

        BrowserChangedColorScheme systemDark ->
            -- only the resolved lightmode changes, and it is not a setting: nothing to save
            n { model | config = Config.View.setSystemDark systemDark model.config }

        UserInputsApiKeyForm input ->
            { model
                | user =
                    model.user
                        |> s_apiKey input
            }
                |> n

        BrowserGotContentsElement result ->
            result
                |> Result.map
                    (\{ element } ->
                        { model
                            | config =
                                model.config
                                    |> s_size
                                        (Just
                                            { width = element.width
                                            , height = element.height
                                            , x = element.x
                                            , y = element.y
                                            }
                                        )
                        }
                    )
                |> Result.withDefault model
                |> n

        BrowserChangedWindowSize w h ->
            { model
                | width = w
                , height = h
                , config = updateSize (w - model.width) (h - model.height) model.config
            }
                |> n

        UserClickedStatusbar ->
            { model
                | statusbar = Statusbar.toggle model.statusbar
            }
                |> n

        UserReleasedEscapeOnStatusbar ->
            { model
                | statusbar = Statusbar.close model.statusbar
            }
                |> n

        UserClickedLayout ->
            let
                ( new, outMsg, cmd ) =
                    PluginInterface.ClickedOnNeutralGround
                        |> Plugin.updateByCoreMsg uc model.plugins
            in
            clearSearch
                { model
                    | user =
                        model.user
                            |> s_hovercard Nothing
                    , plugins = new
                    , pathfinder = model.pathfinder |> s_contextMenu Nothing |> s_helpDropdownOpen False
                    , navbarSubMenu = Nothing
                }
                |> Tuple.mapSecond ((::) (PluginEffect cmd))
                |> updateByPluginOutMsg uc outMsg

        UserClickedNavBack ->
            ( model, NavBackEffect 1 |> List.singleton )

        UserClickedNavHome ->
            ( model, NavPushUrlEffect "/" |> List.singleton )

        UserMiddleClickedNavHome ->
            ( model, Ports.newTab "/" |> CmdEffect |> List.singleton )

        UserDroppedFileOnLoadBox file ->
            ( { model | fileDragOver = False }
            , Ports.deserializeFile file |> CmdEffect |> List.singleton
            )

        UserDraggedFileOverLoadBox dragOver ->
            ( { model | fileDragOver = dragOver }, [] )

        TimeUpdateReset _ ->
            { model
                | user =
                    model.user
                        |> s_auth
                            (case model.user.auth of
                                Authorized auth ->
                                    Authorized
                                        { auth
                                            | requestLimit =
                                                case auth.requestLimit of
                                                    Limited rl ->
                                                        let
                                                            reset =
                                                                max 0 <| rl.reset - 1
                                                        in
                                                        Limited
                                                            { rl
                                                                | reset = reset
                                                                , remaining =
                                                                    if reset == 0 then
                                                                        rl.limit

                                                                    else
                                                                        rl.remaining
                                                            }

                                                    _ ->
                                                        auth.requestLimit
                                        }

                                _ ->
                                    model.user.auth
                            )
            }
                |> n

        UserClickedExampleSearch str ->
            let
                ( search, eff ) =
                    Search.setQuery str model.search
                        |> s_visible True
                        |> Search.triggerSearch str
            in
            update uc (Search.UserFocusSearch |> SearchMsg) model
                |> mapFirst (s_search search)
                |> mapSecond
                    ((++)
                        (eff |> List.map (SearchEffect SearchMsg))
                    )

        UserClickedLogout ->
            let
                ( new, outMsg, cmd ) =
                    Plugin.logout model.plugins
            in
            ( { model
                | plugins = new
                , user =
                    model.user
                        |> s_auth
                            (case model.user.auth of
                                Authorized auth ->
                                    Authorized
                                        { auth | loggingOut = True }

                                _ ->
                                    model.user.auth
                            )
              }
            , [ PluginEffect cmd
              , LogoutEffect
              ]
            )
                |> updateByPluginOutMsg uc outMsg

        LocaleMsg m ->
            let
                ( locale, localeEffects ) =
                    Locale.update m model.config.locale

                newModel =
                    { model
                        | config =
                            model.config
                                |> s_locale locale
                    }

                eff =
                    case m of
                        LocaleMsg.BrowserSentTimezone _ ->
                            [ saveUserSettings newModel ]

                        _ ->
                            []
            in
            ( newModel
            , List.map LocaleEffect localeEffects ++ eff
            )

        SettingsMsg (UserChangedPreferredCurrency currency) ->
            let
                newModel =
                    { model
                        | config =
                            model.config
                                |> s_preferredFiatCurrency currency
                    }
            in
            ( newModel, [ saveUserSettings newModel ] )

        SettingsMsg UserToggledValueDisplay ->
            let
                showInFiat =
                    not model.config.showValuesInFiat

                newModel =
                    { model
                        | config =
                            model.config
                                |> s_showValuesInFiat showInFiat
                    }
            in
            ( newModel, [ saveUserSettings newModel ] )

        SettingsMsg UserToggledBothValueDisplay ->
            let
                showBoth =
                    not model.config.showBothValues

                newModel =
                    { model
                        | config =
                            model.config
                                |> s_showBothValues showBoth
                    }
            in
            ( newModel, [ saveUserSettings newModel ] )

        SettingsMsg UserToggledLiteNetworks ->
            -- the flag changes what every request asks for (Effect.apiHeaders),
            -- so the network list and the capabilities are fetched again: the
            -- statistics arrive without (or with) the lite networks and the
            -- app hides (or shows) them from there on
            let
                newModel =
                    { model
                        | config =
                            model.config
                                |> s_liteNetworks (not model.config.liteNetworks)
                    }
            in
            ( newModel
            , [ saveUserSettings newModel
              , ApiEffect (Effect.Api.GetStatisticsEffect BrowserGotStatistics)
              , ApiEffect (Effect.Api.GetCapabilitiesEffect BrowserGotCapabilities)
              ]
            )

        AddTagDialog smsg ->
            case model.dialog of
                Just (Dialog.AddTag conf) ->
                    let
                        ( nm, eff ) =
                            AddTagDialog.update uc smsg conf
                    in
                    case smsg of
                        BrowserAddedTag _ ->
                            ( model |> s_dialog Nothing, eff )

                        _ ->
                            ( model |> s_dialog (Just (Dialog.AddTag nm))
                            , eff
                            )

                _ ->
                    n model

        ExportDialogMsg smsg ->
            -- Port replies for in-flight exports must run at this top layer,
            -- not inside the dialog-gated branch below: the user may have
            -- closed the export dialog while the JS-side render was still
            -- running, and the export keeps going regardless. Without this
            -- the toolbar spinner / render state would never be reset, and
            -- a BrowserSentBBox reply arriving after dismissal would never
            -- kick off the actual SVG export, so the file would never appear.
            case smsg of
                ExportDialog.BrowserSentBBox bbox ->
                    let
                        ( pathfinder, pathfinderEff ) =
                            Pathfinder.continueImageExport bbox model.pathfinder
                    in
                    ( { model | pathfinder = pathfinder }
                    , List.map PathfinderEffect pathfinderEff
                    )

                ExportDialog.BrowserRenderedGraphForExport ->
                    n { model | pathfinder = Pathfinder.endExportRendering model.pathfinder }

                ExportDialog.BrowserSentExportGraphResult error ->
                    let
                        ( pathfinder, pathfinderEff ) =
                            Pathfinder.finishImageExport error model.pathfinder

                        newDialog =
                            case error of
                                Nothing ->
                                    Nothing

                                Just _ ->
                                    model.dialog
                    in
                    ( { model | pathfinder = pathfinder, dialog = newDialog }
                    , List.map PathfinderEffect pathfinderEff
                    )

                _ ->
                    case model.dialog of
                        Just (Dialog.Export conf) ->
                            let
                                ( export, eff ) =
                                    ExportDialog.update uc smsg conf

                                ( pathfinder, pathfinderEff ) =
                                    Pathfinder.updateByExportMsg uc smsg conf model.pathfinder
                            in
                            ( { model
                                | pathfinder = pathfinder
                                , dialog =
                                    export
                                        |> Dialog.Export
                                        |> Just
                              }
                            , eff ++ List.map PathfinderEffect pathfinderEff
                            )

                        _ ->
                            n model

        SearchMsg m ->
            case m of
                Search.PluginMsg ms ->
                    updatePlugins uc ms model

                Search.UserClicksRecentResultLine rl ->
                    let
                        ( search, _ ) =
                            Search.update m model.search

                        m2 =
                            syncRecentsToPathfinder { model | search = search }

                        route =
                            case ( model.page, rl ) of
                                ( Pathfinder, Search.Address currency address ) ->
                                    Route.Pathfinder.addressRoute
                                        { network = currency
                                        , address = address
                                        }
                                        |> Route.pathfinderRoute

                                ( Pathfinder, Search.Tx currency tx ) ->
                                    Route.Pathfinder.txRoute
                                        { network = currency
                                        , txHash = tx
                                        }
                                        |> Route.pathfinderRoute

                                ( Home, Search.Address currency address ) ->
                                    Route.Pathfinder.addressRoute
                                        { network = currency
                                        , address = address
                                        }
                                        |> Route.pathfinderRoute

                                ( Home, Search.Tx currency tx ) ->
                                    Route.Pathfinder.txRoute
                                        { network = currency
                                        , txHash = tx
                                        }
                                        |> Route.pathfinderRoute

                                ( _, s ) ->
                                    Pathfinder.resultLineToRoute s
                                        |> Route.pathfinderRoute
                    in
                    [ route |> Route.toUrl |> NavPushUrlEffect
                    , saveUserSettings m2
                    ]
                        |> pair m2

                Search.UserClicksResultLine ->
                    let
                        query =
                            Search.query model.search

                        selectedValue =
                            Search.selectedValue model.search
                                |> Maybe.Extra.orElse (Search.firstResult model.search)

                        ( search, _ ) =
                            Search.update m model.search

                        m2 =
                            syncRecentsToPathfinder { model | search = search }

                        resultLineToRoute v =
                            case ( model.page, v ) of
                                ( Pathfinder, Search.Address currency address ) ->
                                    Route.Pathfinder.addressRoute
                                        { network = currency
                                        , address = address
                                        }
                                        |> Route.pathfinderRoute

                                ( Pathfinder, Search.Tx currency tx ) ->
                                    Route.Pathfinder.txRoute
                                        { network = currency
                                        , txHash = tx
                                        }
                                        |> Route.pathfinderRoute

                                ( Home, Search.Address currency address ) ->
                                    Route.Pathfinder.addressRoute
                                        { network = currency
                                        , address = address
                                        }
                                        |> Route.pathfinderRoute

                                ( Home, Search.Tx currency tx ) ->
                                    Route.Pathfinder.txRoute
                                        { network = currency
                                        , txHash = tx
                                        }
                                        |> Route.pathfinderRoute

                                ( _, s ) ->
                                    Pathfinder.resultLineToRoute s
                                        |> Route.pathfinderRoute
                    in
                    if String.isEmpty query then
                        n model

                    else
                        case selectedValue of
                            Just value ->
                                [ value
                                    |> resultLineToRoute
                                    |> Route.toUrl
                                    |> NavPushUrlEffect
                                , saveUserSettings m2
                                ]
                                    |> pair m2

                            Nothing ->
                                if Search.isMultiIdentifierInput query then
                                    Pathfinder.multiSearch query model.pathfinder
                                        |> mapFirst (flip s_pathfinder model)
                                        |> mapSecond
                                            (List.map PathfinderEffect
                                                >> (::)
                                                    (Route.Pathfinder.Root
                                                        |> Route.pathfinderRoute
                                                        |> Route.toUrl
                                                        |> NavPushUrlEffect
                                                    )
                                            )

                                else if Search.hasNoResults model.search then
                                    -- say why instead of silently doing nothing
                                    notifyIdentifierNotFound query m2

                                else
                                    n m2

                Search.UserClickedCloseCurrencyPicker ->
                    clearSearch { model | dialog = Nothing }

                Search.UserPicksCurrency currency ->
                    let
                        pathfinderEffects =
                            Search.query model.search
                                |> Search.getMulti
                                |> List.Extra.uncons
                                |> Maybe.map
                                    (\( fst, rest ) ->
                                        rest
                                            |> List.Extra.uncons
                                            |> Maybe.map
                                                (\( snd, rest2 ) ->
                                                    fst
                                                        :: snd
                                                        :: rest2
                                                        |> List.map (Route.Pathfinder.AddressHop Route.Pathfinder.NormalAddress)
                                                        |> Route.Pathfinder.Path currency
                                                )
                                            |> Maybe.withDefault
                                                (Route.Pathfinder.Address fst Nothing
                                                    |> Route.Pathfinder.Network currency
                                                )
                                    )
                                |> Maybe.map
                                    (Route.pathfinderRoute
                                        >> Route.toUrl
                                        >> NavPushUrlEffect
                                        >> List.singleton
                                    )
                                |> Maybe.withDefault []

                        ( search, searchEffects ) =
                            Search.update m model.search
                    in
                    clearSearch { model | search = search, dialog = Nothing }
                        |> mapSecond ((++) pathfinderEffects)
                        |> mapSecond ((++) (List.map (SearchEffect SearchMsg) searchEffects))

                _ ->
                    let
                        ( search, searchEffects ) =
                            Search.update m model.search
                    in
                    ( { model | search = search }
                    , List.map (SearchEffect SearchMsg) searchEffects
                    )

        PathfinderMsg Pathfinder.UserReleasedEscape ->
            if model.statusbar.visible then
                -- Escape closes the open statusbar first; the Pathfinder
                -- (deselect, cancel) only sees it once the statusbar is closed
                { model
                    | statusbar = Statusbar.close model.statusbar
                }
                    |> n

            else
                updatePathfinderMsg uc Pathfinder.UserReleasedEscape model

        PathfinderMsg m ->
            updatePathfinderMsg uc m model

        BrowserGotDeserializedGS (( filename, data ) as payload) ->
            if
                RD.isLoading model.capabilities
                    || RD.isNotAsked model.capabilities
                    || RD.isLoading model.stats
                    || RD.isNotAsked model.stats
            then
                -- A graph handed over to a fresh tab ("Open in new tab",
                -- Ctrl+D) or a ?import= deep link arrives at boot, before
                -- /capabilities has answered. Loading it decides per network
                -- which optional requests it may fire (pair-edge discovery,
                -- conversions), and without the answer every network counts
                -- as fully enabled -- so it waits, exactly as a deep link does.
                -- It waits for the statistics too: they say which networks the
                -- backend serves, and until they arrive every network counts as
                -- served, so the lite nodes of the file would be requested (403).
                ( model, [ PostponeDeserializeEffect payload ] )

            else
                let
                    ( newPluginsState, outMsg, cmdp ) =
                        PluginInterface.Reset
                            |> Plugin.updateByCoreMsg uc model.plugins
                in
                ( { model | plugins = newPluginsState }
                , [ PluginEffect cmdp ]
                )
                    |> updateByPluginOutMsg uc outMsg
                    |> (\( mdl, eff ) ->
                            deserialize uc Nothing filename data mdl
                                |> mapSecond ((++) eff)
                       )

        UserClickedConfirm ms ->
            update uc ms model |> Tuple.mapFirst (s_dialog Nothing)

        UserClickedOption ms ->
            update uc ms model |> Tuple.mapFirst (s_dialog Nothing)

        UserClickedOutsideDialog ms ->
            if model.dialogDrag.moved then
                -- the click that ends a drag released outside the dialog
                n { model | dialogDrag = model.dialogDrag |> s_moved False }

            else
                update uc ms model |> Tuple.mapFirst (s_dialog Nothing)

        UserPressedDialogOverlay ->
            n { model | dialogDrag = model.dialogDrag |> s_moved False }

        UserGrabbedDialog x y ->
            let
                drag =
                    model.dialogDrag
            in
            n
                { model
                    | dialogDrag =
                        { drag
                            | grab = Just { x = x, y = y, offsetX = drag.offsetX, offsetY = drag.offsetY }
                            , moved = False
                        }
                }

        UserDraggedDialog x y ->
            case model.dialogDrag.grab of
                Just grab ->
                    let
                        -- the grabbed header stays under the pointer, so
                        -- keeping the pointer on screen keeps the header there
                        clampedX =
                            clamp 0 (toFloat model.width) x

                        clampedY =
                            clamp 0 (toFloat model.height) y
                    in
                    n
                        { model
                            | dialogDrag =
                                { grab = Just grab
                                , offsetX = grab.offsetX + clampedX - grab.x
                                , offsetY = grab.offsetY + clampedY - grab.y
                                , moved = True
                                , overHandle = True
                                }
                        }

                Nothing ->
                    n model

        UserHoveredDialogHandle over ->
            let
                drag =
                    model.dialogDrag
            in
            n { model | dialogDrag = { drag | overHandle = over } }

        UserReleasedDialog ->
            let
                drag =
                    model.dialogDrag
            in
            n { model | dialogDrag = { drag | grab = Nothing } }

        PluginMsg msgValue ->
            updatePlugins uc msgValue model

        UserClosesNotification ->
            n { model | notifications = Notification.pop model.notifications }

        LocaleSelectBoxMsg subMsg ->
            let
                ( selectBox, outMsg ) =
                    model.localeSelectBox
                        |> TSelectBox.update subMsg

                newModel =
                    { model | localeSelectBox = selectBox }
            in
            case outMsg of
                TSelectBox.Selected x ->
                    switchLocale x newModel

                TSelectBox.NoSelection ->
                    n newModel

                TSelectBox.Hovered _ ->
                    n newModel

                TSelectBox.Unhovered ->
                    n newModel

        NotificationMsg ms ->
            n { model | notifications = Notification.update ms model.notifications }

        ShowNotification nt ->
            let
                ( notifications, notificationEffects ) =
                    Notification.add nt model.notifications
            in
            ( { model
                | notifications = notifications
              }
            , List.map NotificationEffect notificationEffects
            )

        BrowserGotUncaughtError value ->
            let
                uncaughtStructuredDecoder =
                    Json.Decode.map4
                        (\messageKey titleKey variables moreInfo ->
                            { messageKey = messageKey
                            , titleKey = titleKey
                            , variables = variables
                            , moreInfo = moreInfo
                            }
                        )
                        (Json.Decode.field "messageKey" Json.Decode.string)
                        (Json.Decode.maybe (Json.Decode.field "titleKey" Json.Decode.string))
                        (Json.Decode.oneOf
                            [ Json.Decode.field "variables" (Json.Decode.list Json.Decode.string)
                            , Json.Decode.succeed []
                            ]
                        )
                        (Json.Decode.oneOf
                            [ Json.Decode.field "moreInfo" (Json.Decode.list Json.Decode.string)
                            , Json.Decode.succeed []
                            ]
                        )

                uncaughtLegacyDecoder =
                    Json.Decode.map
                        (\message ->
                            { messageKey = "uncaught-error-message"
                            , titleKey = Just "An error occurred"
                            , variables = []
                            , moreInfo = [ message ]
                            }
                        )
                        (Json.Decode.field "message" Json.Decode.string)

                uncaughtDecoder =
                    Json.Decode.oneOf
                        [ uncaughtStructuredDecoder
                        , uncaughtLegacyDecoder
                        ]
            in
            value
                |> Json.Decode.decodeValue uncaughtDecoder
                |> Result.Extra.unpack
                    (Json.Decode.errorToString
                        >> Ports.console
                        >> CmdEffect
                        >> List.singleton
                        >> pair model
                    )
                    (\decoded ->
                        let
                            notification =
                                Notification.errorDefault decoded.messageKey
                                    |> (\n ->
                                            case decoded.titleKey of
                                                Just titleKey ->
                                                    Notification.map (s_title (Just titleKey)) n

                                                Nothing ->
                                                    n
                                       )
                                    |> Notification.map (s_variables decoded.variables)
                                    |> Notification.map (s_moreInfo decoded.moreInfo)

                            ( notifications, eff ) =
                                Notification.add notification model.notifications
                        in
                        ( { model | notifications = notifications }
                        , List.map NotificationEffect eff
                        )
                    )

        DebouncePluginOutMsg outMsg ->
            updateByPluginOutMsg uc [ outMsg ] ( model, [] )


apiRateExceededError : Locale.Model -> Auth -> Notification
apiRateExceededError locale auth =
    let
        limited =
            case auth of
                Authorized { requestLimit } ->
                    case requestLimit of
                        Limited l ->
                            Just l

                        Unlimited ->
                            Nothing

                        UnknownLimit ->
                            Nothing

                _ ->
                    Nothing
    in
    Notification.errorDefault
        (limited
            |> Maybe.map
                (\_ ->
                    "Info-request-limit-exceeded-with-details"
                )
            |> Maybe.withDefault "Info-request-limit-exceeded"
        )
        |> Notification.map (s_title (Just "request limit exceeded"))
        |> Notification.map
            (s_variables
                (limited
                    |> Maybe.map
                        (\{ limit, interval } ->
                            [ String.fromInt limit
                            , requestLimitIntervalToString interval
                                |> Locale.string locale
                            ]
                        )
                    |> Maybe.withDefault []
                )
            )


switchLocale : String -> Model key -> ( Model key, List Effect )
switchLocale loc model =
    let
        locale =
            Locale.switch loc model.config.locale

        newModel =
            { model
                | config =
                    model.config
                        |> s_locale locale
            }
    in
    ( newModel
    , [ Locale.getTranslationEffect loc
            |> LocaleEffect
      , saveUserSettings newModel
      ]
    )


{-| Carry out the shell-level work `Update.Pathfinder` asked for.

Every Pathfinder message now reaches `Update.Pathfinder.updateByMsg`; the ones that
also need something only the top-level model can do come back as an `OutMsg` and are
handled here. Previously this file intercepted a dozen `PathfinderMsg` variants
before they reached the Pathfinder at all, which meant dispatch depended on the
order of case branches in two files -- and left two Pathfinder handlers unreachable.

-}
applyPathfinderOutMsgs : Config -> List Pathfinder.OutMsg -> ( Model key, List Effect ) -> ( Model key, List Effect )
applyPathfinderOutMsgs uc outMsgs acc =
    List.foldl (applyPathfinderOutMsg uc) acc outMsgs


applyPathfinderOutMsg : Config -> Pathfinder.OutMsg -> ( Model key, List Effect ) -> ( Model key, List Effect )
applyPathfinderOutMsg uc pathfinderOutMsg ( model, effects ) =
    (case pathfinderOutMsg of
        Pathfinder.ShowLegendDialog ->
            let
                closemsg =
                    UserClosesDialog
            in
            n
                { model
                    | dialog =
                        Just
                            ({ html = legendView model.config closemsg
                             , defaultMsg = closemsg
                             }
                                |> Dialog.Custom
                            )
                }

        Pathfinder.ShowActorDialog actor ->
            n
                { model
                    | dialog =
                        Just
                            ({ html = ActorDialog.view { closeMsg = UserClosesDialog, showTagsMsg = UserClickedShowActorTags actor.id actor.label } actor
                             , defaultMsg = UserClosesDialog
                             }
                                |> Dialog.CustomWithVc
                            )
                }

        Pathfinder.ShowShortcutsDialog ->
            n
                { model
                    | dialog =
                        Just
                            ({ html = ShortcutsDialog.view UserClosesDialog
                             , defaultMsg = UserClosesDialog
                             }
                                |> Dialog.CustomWithVc
                            )
                }

        Pathfinder.ConfirmRestart ->
            n
                { model
                    | dialog =
                        { message = Locale.string model.config.locale "Note-not-recoverable"
                        , confirmText = Just "Confirm-delete"
                        , cancelText = Just "Cancel"
                        , title = "Confirm-clear-dashboard"
                        , onYes = PathfinderMsg Pathfinder.UserClickedRestartYes
                        , onNo = NoOp
                        }
                            |> Dialog.confirm
                            |> Just
                }

        Pathfinder.Restart ->
            let
                ( m, cmd ) =
                    Init.Pathfinder.init (Model.userSettingsFromMainModel model)
                        |> Tuple.mapFirst
                            (\pf ->
                                { pf
                                    | networkCapabilities = model.pathfinder.networkCapabilities
                                    , generation = model.pathfinder.generation + 1
                                }
                            )

                ( newPluginsState, outMsg, cmdp ) =
                    PluginInterface.Reset
                        |> Plugin.updateByCoreMsg uc model.plugins
            in
            ( { model | pathfinder = m, plugins = newPluginsState }
            , [ CmdEffect (cmd |> Cmd.map PathfinderMsg) ]
            )
                |> updateByPluginOutMsg uc outMsg
                |> Tuple.mapSecond
                    ((++)
                        [ PluginEffect cmdp
                        , Route.Pathfinder.Root
                            |> Route.pathfinderRoute
                            |> Route.toUrl
                            |> NavPushUrlEffect
                        , Ports.setDirty False |> CmdEffect
                        ]
                    )

        Pathfinder.SaveUserSettings ->
            ( model, [ saveUserSettings model ] )

        Pathfinder.ChangedDisplaySettings dsm ->
            case dsm of
                Pathfinder.UserClickedToggleDatesInUserLocale ->
                    toggleShowDatesInUserLocale model

                Pathfinder.UserClickedToggleSnapToGrid ->
                    toggleSnapToGrid model

                Pathfinder.UserClickedToggleShowTimeZoneOffset ->
                    toggleShowTimeZoneOffset model

                Pathfinder.UserClickedToggleHighlightClusterFriends ->
                    toggleHighlightClusterFriends model

                Pathfinder.UserClickedToggleAvoidOverlapingNodes ->
                    toggleAvoidOverlapingNodes model

                Pathfinder.UserClickedToggleShowTxTimestamp ->
                    togglShowTimestampOnTxEdge model

                Pathfinder.UserClickedToggleDisplaySettings ->
                    n model

                Pathfinder.UserClickedToggleValueDetail ->
                    let
                        option =
                            case model.config.locale.valueDetail of
                                Locale.Exact ->
                                    "magnitude"

                                _ ->
                                    "exact"

                        newModel =
                            { model
                                | config =
                                    model.config
                                        |> s_locale (Locale.changeValueDetail option model.config.locale)
                            }
                    in
                    ( newModel, [ saveUserSettings newModel ] )

                Pathfinder.UserClickedToggleShowHash ->
                    let
                        showHash =
                            not model.config.showHash

                        newModel =
                            { model
                                | config =
                                    model.config
                                        |> s_showHash showHash
                            }
                    in
                    ( newModel, [ saveUserSettings newModel ] )

                Pathfinder.UserClickedToggleValueDisplay ->
                    update uc (UserToggledValueDisplay |> SettingsMsg) model

                Pathfinder.UserClickedToggleBothValueDisplay ->
                    update uc (UserToggledBothValueDisplay |> SettingsMsg) model

        Pathfinder.OpenTagsListDialog id tags ->
            let
                pathfinder =
                    model.pathfinder

                isClusterOnly =
                    case Dict.get id pathfinder.tagSummaries of
                        Just (Model.Pathfinder.HasTagSummaryOnlyWithCluster _) ->
                            True

                        Just Model.Pathfinder.HasClusterTagsOnlyButNoDirect ->
                            True

                        _ ->
                            False

                clusterNoAddresses =
                    pathfinder.network.addresses
                        |> Dict.get id
                        |> Maybe.andThen (.data >> RD.toMaybe)
                        |> Maybe.map Id.initClusterIdFromAddress
                        |> Maybe.andThen (\cid -> Dict.get cid pathfinder.clusters)
                        |> Maybe.andThen RD.toMaybe
                        |> Maybe.map .noAddresses
                        |> Maybe.withDefault 0

                hasAddressTags =
                    not isClusterOnly && not (List.isEmpty tags.addressTags)

                showAddressTab =
                    True

                showClusterTab =
                    clusterNoAddresses > 1

                needsClusterTags =
                    showClusterTab

                clusterEffect =
                    if needsClusterTags then
                        fetchClusterTagsEffect id pathfinder

                    else
                        []

                finalActiveTab =
                    if not hasAddressTags && showClusterTab then
                        Dialog.ClusterTagsTab

                    else
                        Dialog.AddressTagsTab

                finalClusterTagsState =
                    if needsClusterTags then
                        Dialog.ClusterTagsLoading

                    else
                        Dialog.ClusterTagsNotLoaded

                addressTable =
                    TagsTable.init "addressTagsTable"

                addressTagsConf =
                    addressTagsInfiniteTableConfig id

                ( addressTableWithData, addressCmd, addressEff ) =
                    InfiniteTable.setData
                        addressTagsConf
                        addressTagsFilter
                        tags.nextPage
                        tags.addressTags
                        addressTable
            in
            ( { model
                | pathfinder = pathfinder
                , dialog =
                    Just
                        (Dialog.TagsList
                            { addressTagsTable = addressTableWithData
                            , clusterTagsState = finalClusterTagsState
                            , activeTab = finalActiveTab
                            , showAddressTab = showAddressTab
                            , showClusterTab = showClusterTab
                            , hasAddressTags = hasAddressTags
                            , id = id
                            , closeMsg = UserClosesDialog
                            }
                        )
              }
            , clusterEffect
                ++ (CmdEffect (Cmd.map TagsListDialogAddressTableMsg addressCmd) :: List.map ApiEffect addressEff)
            )

        Pathfinder.SetClusterTagsInDialog id tags ->
            case model.dialog of
                Just (Dialog.TagsList config) ->
                    if config.id == id then
                        let
                            clusterTable =
                                TagsTable.init "clusterTagsTable"

                            clusterConf =
                                clusterTagsInfiniteTableConfig id model.pathfinder

                            ( clusterTableWithData, clusterCmd, clusterEff ) =
                                InfiniteTable.setData
                                    clusterConf
                                    (clusterTagsFilter id)
                                    tags.nextPage
                                    tags.addressTags
                                    clusterTable
                        in
                        ( { model
                            | dialog =
                                Just
                                    (Dialog.TagsList
                                        { config
                                            | clusterTagsState = Dialog.ClusterTagsLoaded clusterTableWithData
                                        }
                                    )
                          }
                        , CmdEffect (Cmd.map TagsListDialogClusterTableMsg clusterCmd) :: List.map ApiEffect clusterEff
                        )

                    else
                        n model

                _ ->
                    n model

        Pathfinder.AppendAddressTagsInDialog id tags ->
            case model.dialog of
                Just (Dialog.TagsList config) ->
                    if config.id == id then
                        let
                            ( tbl, cmd, eff ) =
                                InfiniteTable.appendData
                                    (addressTagsInfiniteTableConfig id)
                                    addressTagsFilter
                                    tags.nextPage
                                    tags.addressTags
                                    config.addressTagsTable
                        in
                        ( { model
                            | dialog =
                                Just
                                    (Dialog.TagsList
                                        { config | addressTagsTable = tbl }
                                    )
                          }
                        , CmdEffect (Cmd.map TagsListDialogAddressTableMsg cmd) :: List.map ApiEffect eff
                        )

                    else
                        n model

                _ ->
                    n model

        Pathfinder.AppendClusterTagsInDialog id tags ->
            case model.dialog of
                Just (Dialog.TagsList config) ->
                    if config.id == id then
                        case config.clusterTagsState of
                            Dialog.ClusterTagsLoaded tbl ->
                                let
                                    ( newTbl, cmd, eff ) =
                                        InfiniteTable.appendData
                                            (clusterTagsInfiniteTableConfig id model.pathfinder)
                                            (clusterTagsFilter id)
                                            tags.nextPage
                                            tags.addressTags
                                            tbl
                                in
                                ( { model
                                    | dialog =
                                        Just
                                            (Dialog.TagsList
                                                { config | clusterTagsState = Dialog.ClusterTagsLoaded newTbl }
                                            )
                                  }
                                , CmdEffect (Cmd.map TagsListDialogClusterTableMsg cmd) :: List.map ApiEffect eff
                                )

                            _ ->
                                n model

                    else
                        n model

                _ ->
                    n model

        Pathfinder.IdentifierNotFound query ->
            notifyIdentifierNotFound query model

        Pathfinder.OpenAddTagDialog id ->
            n
                { model
                    | dialog =
                        Just
                            (Dialog.AddTag
                                { id = id
                                , closeMsg = UserClosesDialog
                                , addTagMsg = AddTagDialog (UserClickedAddTag id)
                                , search = Search.init Search.SearchActorsOnly
                                , selectedActor = Nothing
                                , walletType = Nothing
                                , description = ""
                                }
                            )
                }

        Pathfinder.OpenExportDialog time ->
            time
                |> Maybe.map
                    (\t ->
                        Dialog.initExportConfig uc
                            { filenameBase = model.pathfinder.name
                            , closeMsg = UserClosesDialog
                            , time = t
                            , selection = model.pathfinder.selection
                            , nodeCount =
                                Dict.size model.pathfinder.network.addresses
                                    + Dict.size model.pathfinder.network.txs
                            }
                            |> Dialog.Export
                            |> Just
                            |> flip s_dialog model
                            |> n
                    )
                |> Maybe.withDefault
                    ( model
                    , Time.now
                        |> Task.perform (Just >> Pathfinder.UserClickedExportGraph >> PathfinderMsg)
                        |> CmdEffect
                        |> List.singleton
                    )

        Pathfinder.CloseExportDialog ->
            case model.dialog of
                Just (Dialog.Export _) ->
                    n { model | dialog = Nothing }

                _ ->
                    n model

        Pathfinder.CloseTopmostOverlay ->
            n (model |> s_dialog Nothing |> s_notifications (model.notifications |> Notification.pop))

        Pathfinder.RegisterConversionAsset network config ->
            n
                { model
                    | config =
                        model.config
                            |> s_locale (Locale.registerSwapAsset network config model.config.locale)
                }
    )
        |> Tuple.mapSecond ((++) effects)


{-| Tell the plugins about graph changes they subscribe to.

Reads the message rather than an `OutMsg` because the payload is the message's own:
these are core-to-plugin notifications, not requests from the Pathfinder.

-}
notifyPluginsOfPathfinderMsg : Config -> Pathfinder.Msg -> ( Model key, List Effect ) -> ( Model key, List Effect )
notifyPluginsOfPathfinderMsg uc msg ( model, effects ) =
    case msg of
        Pathfinder.BrowserGotBulkAddresses addresses ->
            let
                ( new, outMsg, cmd ) =
                    addresses
                        |> List.map (\x -> { address = x.address, currency = x.currency })
                        |> PluginInterface.AddressesAdded
                        |> Plugin.updateByCoreMsg uc model.plugins
            in
            ( { model | plugins = new }, PluginEffect cmd :: effects )
                |> updateByPluginOutMsg uc outMsg

        Pathfinder.InternalPathfinderAddedAddress addressId ->
            let
                ( new, outMsg, cmd ) =
                    addressId
                        |> Address.fromPathfinderId
                        |> List.singleton
                        |> PluginInterface.AddressesAdded
                        |> Plugin.updateByCoreMsg uc model.plugins
            in
            ( { model | plugins = new }, PluginEffect cmd :: effects )
                |> updateByPluginOutMsg uc outMsg

        Pathfinder.BrowserGotClusterData _ data ->
            let
                ( new, outMsg, cmd ) =
                    { currency = data.currency, entity = data.cluster }
                        |> List.singleton
                        |> PluginInterface.EntitiesAdded
                        |> Plugin.updateByCoreMsg uc model.plugins
            in
            ( { model | plugins = new }, PluginEffect cmd :: effects )
                |> updateByPluginOutMsg uc outMsg

        Pathfinder.PluginMsg ms ->
            -- Routed through the Pathfinder first, so undo/redo sees it.
            updatePlugins uc ms model
                |> Tuple.mapSecond ((++) effects)

        _ ->
            ( model, effects )


updatePathfinderMsg : Config -> Pathfinder.Msg -> Model key -> ( Model key, List Effect )
updatePathfinderMsg uc m model =
    let
        pathfinderOld =
            model.pathfinder

        ( pathfinder, pathfinderEffects, outMsgs ) =
            Pathfinder.update uc m model.pathfinder

        ( newModel, newEffects ) =
            ( { model | pathfinder = pathfinder }
            , List.map PathfinderEffect pathfinderEffects
            )
                |> applyPathfinderOutMsgs uc outMsgs
                |> notifyPluginsOfPathfinderMsg uc m
                |> syncRecentSearches pathfinderOld
                |> syncFilterPreferences pathfinderOld
    in
    if newModel.pathfinder.network == pathfinderOld.network && newModel.pathfinder.annotations == pathfinderOld.annotations then
        ( newModel, newEffects )

    else
        let
            ( newPluginsState, outMsg, cmd ) =
                (PluginInterface.PathfinderGraphChanged |> PluginInterface.InMsgsPathfinder)
                    |> Plugin.updateByCoreMsg uc model.plugins
        in
        ( { newModel | plugins = newPluginsState }, newEffects ++ [ PluginEffect cmd ] )
            |> updateByPluginOutMsg uc outMsg


{-| Mirror the Pathfinder's recent searches into the user settings.

This used to sit in the catch-all's default branch only, so a message that took one
of the special branches -- Escape, a bulk address load, a plugin message -- could
change the recent searches without persisting them. It applies to every Pathfinder
message now.

-}
syncRecentSearches : Model.Pathfinder.Model -> ( Model key, List Effect ) -> ( Model key, List Effect )
syncRecentSearches pathfinderOld ( model, effects ) =
    if model.pathfinder.search.recentSearches == pathfinderOld.search.recentSearches then
        ( model, effects )

    else
        let
            synced =
                syncRecentsFromPathfinder model
        in
        ( synced, effects ++ [ saveUserSettings synced ] )


{-| Persist the on-graph filter preferences (the tiny-transfer limit, whether
the overview map is hidden) once a Pathfinder message changed them.
-}
syncFilterPreferences : Model.Pathfinder.Model -> ( Model key, List Effect ) -> ( Model key, List Effect )
syncFilterPreferences pathfinderOld ( model, effects ) =
    if
        (model.pathfinder.graphFilter.limit == pathfinderOld.graphFilter.limit)
            && (model.pathfinder.overview.visibility == pathfinderOld.overview.visibility)
    then
        ( model, effects )

    else
        ( model, effects ++ [ saveUserSettings model ] )


updateByPluginOutMsg : Config -> List Plugin.OutMsg -> ( Model key, List Effect ) -> ( Model key, List Effect )
updateByPluginOutMsg uc outMsgs ( mo, effects ) =
    let
        updateGraphByPluginOutMsg model eff subMsg =
            let
                ( pathfinder, pathfinderEffect ) =
                    Pathfinder.updateByPluginOutMsg uc [ subMsg ] model.pathfinder
            in
            ( { model
                | pathfinder = pathfinder
              }
            , eff
                ++ List.map PathfinderEffect pathfinderEffect
            )
    in
    outMsgs
        |> List.foldl
            (\msg ( model, eff ) ->
                case Log.truncate "outMsg" msg of
                    PluginInterface.UpdateAddresses _ _ ->
                        updateGraphByPluginOutMsg model eff msg

                    PluginInterface.UpdateAddressesByRootAddress _ _ ->
                        updateGraphByPluginOutMsg model eff msg

                    PluginInterface.UpdateAddressesByEntityPathfinder _ _ ->
                        updateGraphByPluginOutMsg model eff msg

                    PluginInterface.OutMsgsPathfinder (PluginInterface.ShowPathsInPathfinder _ _) ->
                        updateGraphByPluginOutMsg model eff msg

                    PluginInterface.OutMsgsPathfinder (PluginInterface.ShowPathsInPathfinderWithConfig _ _ _) ->
                        updateGraphByPluginOutMsg model eff msg

                    PluginInterface.PushUrl url ->
                        ( model
                        , url
                            |> NavPushUrlEffect
                            |> List.singleton
                            |> (++) eff
                        )

                    PluginInterface.Back steps ->
                        ( model
                        , NavBackEffect steps
                            |> List.singleton
                            |> (++) eff
                        )

                    PluginInterface.GetEntitiesForAddresses addresses toMsg ->
                        let
                            -- separate loaded clusters from loading ones
                            clustersDisabled currency =
                                model.capabilities
                                    |> RD.toMaybe
                                    |> Maybe.map
                                        (\caps ->
                                            NetworkCapabilities.supports NetworkCapabilities.Clusters caps currency
                                                |> not
                                        )
                                    |> Maybe.withDefault False

                            ( ready, loading ) =
                                addresses
                                    |> List.foldl
                                        (\address ( ready_, loading_ ) ->
                                            let
                                                addressData =
                                                    Dict.get (Id.initFromRecord address) model.pathfinder.network.addresses
                                                        |> Maybe.map .data
                                            in
                                            if clustersDisabled address.currency then
                                                -- the backend serves no cluster data on this network;
                                                -- since account-model clusters are singletons, derive
                                                -- the cluster from the address itself instead of
                                                -- fetching (which would 501), and keep polling while
                                                -- the address data is still on its way
                                                case addressData of
                                                    Just (RD.Success a) ->
                                                        ( ( address, Util.Data.selfCluster a ) :: ready_, loading_ )

                                                    Just RD.Loading ->
                                                        ( ready_, address :: loading_ )

                                                    Just RD.NotAsked ->
                                                        ( ready_, address :: loading_ )

                                                    _ ->
                                                        ( ready_, loading_ )

                                            else
                                                case
                                                    addressData
                                                        |> Maybe.andThen RD.toMaybe
                                                        |> Maybe.andThen
                                                            (\a ->
                                                                Dict.get (Id.initClusterIdFromAddress a) model.pathfinder.clusters
                                                            )
                                                of
                                                    Just RD.Loading ->
                                                        ( ready_, address :: loading_ )

                                                    Just (RD.Success c) ->
                                                        ( ( address, c ) :: ready_, loading_ )

                                                    _ ->
                                                        ( ready_, loading_ )
                                        )
                                        ( [], [] )
                        in
                        ready
                            |> (\entities ->
                                    let
                                        ( new, outMsg, cmd ) =
                                            Plugin.update uc (toMsg entities) model.plugins

                                        tryAgain =
                                            if List.isEmpty loading then
                                                []

                                            else
                                                Process.sleep 100
                                                    |> Task.perform
                                                        (\_ ->
                                                            PluginInterface.GetEntitiesForAddresses
                                                                loading
                                                                toMsg
                                                                |> DebouncePluginOutMsg
                                                        )
                                                    |> CmdEffect
                                                    |> List.singleton
                                    in
                                    ( { model
                                        | plugins = new
                                      }
                                    , PluginEffect cmd
                                        :: eff
                                        ++ tryAgain
                                    )
                                        |> updateByPluginOutMsg uc outMsg
                               )

                    PluginInterface.GetEntities _ toMsg ->
                        (Dict.values model.pathfinder.clusters
                            |> List.filterMap RD.toMaybe
                        )
                            |> (\ents ->
                                    let
                                        ( new, outMsg, cmd ) =
                                            Plugin.update uc (toMsg ents) model.plugins
                                    in
                                    ( { model
                                        | plugins = new
                                      }
                                    , PluginEffect cmd :: eff
                                    )
                                        |> updateByPluginOutMsg uc outMsg
                               )

                    PluginInterface.OutMsgsPathfinder (PluginInterface.GetPathfinderGraphJson toMsg) ->
                        let
                            serialized =
                                Pathfinder.encode model.pathfinder

                            ( new, outMsg, cmd ) =
                                Plugin.update uc (toMsg serialized) model.plugins
                        in
                        ( { model
                            | plugins = new
                          }
                        , PluginEffect cmd :: eff
                        )
                            |> updateByPluginOutMsg uc outMsg

                    PluginInterface.OutMsgsPathfinder (PluginInterface.GetAddressesShown toMsg) ->
                        let
                            data =
                                model.pathfinder.network.addresses |> Dict.values

                            ( new, outMsg, cmd ) =
                                Plugin.update uc (toMsg data) model.plugins
                        in
                        ( { model
                            | plugins = new
                          }
                        , PluginEffect cmd :: eff
                        )
                            |> updateByPluginOutMsg uc outMsg

                    PluginInterface.Deserialize filename data ->
                        -- The plugin names the graph it opens (e.g. after the
                        -- record it belongs to), so downloads carry that name.
                        deserialize uc (Just filename) filename data model
                            |> mapSecond ((++) eff)

                    PluginInterface.SendToPort value ->
                        ( model
                        , value
                            |> Ports.pluginsOut
                            |> CmdEffect
                            |> List.singleton
                            |> (++) eff
                        )

                    PluginInterface.ApiRequest effect ->
                        ( model
                        , (Effect.Api.map PluginMsg effect |> ApiEffect) :: eff
                        )

                    PluginInterface.ShowDialog conf ->
                        ( { model
                            | dialog =
                                Dialog.mapMsg PluginMsg conf
                                    |> Just
                          }
                        , eff
                        )

                    PluginInterface.CloseDialog ->
                        ( { model
                            | dialog = Nothing
                          }
                        , eff
                        )

                    PluginInterface.ShowNotification nt ->
                        let
                            ( notifications, notificationEffects ) =
                                Notification.add nt model.notifications
                        in
                        ( { model
                            | notifications = notifications
                          }
                        , List.map NotificationEffect notificationEffects ++ eff
                        )
            )
            ( mo, effects )


updateByUrl : Config -> Url -> Model key -> ( Model key, List Effect )
updateByUrl uc url model =
    let
        routeConfig =
            model.stats
                |> RD.map (.currencies >> List.map .name)
                |> RD.withDefault []
                |> (\c ->
                        { pathfinder = { networks = c }
                        }
                   )

        focusSearchEffect =
            Browser.Dom.focus Search.searchInputId
                |> Task.attempt (\_ -> NoOp)
                |> CmdEffect
    in
    Route.parse routeConfig url
        |> Maybe.map2
            (\oldRoute route ->
                case route of
                    Route.Home ->
                        ( { model
                            | page = Home
                            , url = url
                            , navbarSubMenu = Nothing
                            , search =
                                model.search
                                    |> s_searchType
                                        (Search.initSearchAddressAndTxs Nothing)
                          }
                        , case oldRoute of
                            Route.Home ->
                                []

                            _ ->
                                [ focusSearchEffect ]
                        )

                    Route.Stats ->
                        ( { model
                            | page = Stats
                            , url = url
                            , navbarSubMenu = Nothing
                          }
                        , case oldRoute of
                            Route.Stats ->
                                []

                            _ ->
                                [ ApiEffect (Effect.Api.GetStatisticsEffect BrowserGotStatistics) ]
                        )

                    Route.Settings ->
                        ( { model
                            | page = Model.Settings
                            , url = url
                            , navbarSubMenu = Nothing
                          }
                        , []
                        )

                    Route.RetiredGraph ->
                        ( { model
                            | page = Model.RetiredGraph
                            , url = url
                            , navbarSubMenu = Nothing
                          }
                        , []
                        )

                    Route.Pathfinder pfRoute ->
                        let
                            -- Whether the URL loads an address/tx. Two things hang
                            -- on it: the search auto-focus is skipped (the focused
                            -- input swallows keyboard events, e.g. arrow-key
                            -- navigation, that the user expects to act on the
                            -- selected node), and the load waits for the
                            -- /capabilities answer, which decides per network
                            -- which optional requests it may issue.
                            pfRouteLoadsContent =
                                case pfRoute of
                                    Route.Pathfinder.Network _ (Route.Pathfinder.Address _ _) ->
                                        True

                                    Route.Pathfinder.Network _ (Route.Pathfinder.Tx _) ->
                                        True

                                    Route.Pathfinder.Network _ (Route.Pathfinder.Relation _ _) ->
                                        True

                                    Route.Pathfinder.Path _ _ ->
                                        True

                                    _ ->
                                        False

                            capabilitiesPending =
                                RD.isLoading model.capabilities || RD.isNotAsked model.capabilities
                        in
                        if pfRouteLoadsContent && capabilitiesPending then
                            ( model, [ PostponeUpdateByUrlEffect url ] )

                        else
                            let
                                ( pfn, graphEffect ) =
                                    Pathfinder.updateByRoute uc pfRoute model.pathfinder

                                focusEffect =
                                    case ( oldRoute, pfRouteLoadsContent ) of
                                        ( Route.Pathfinder _, _ ) ->
                                            []

                                        ( _, True ) ->
                                            []

                                        _ ->
                                            [ focusSearchEffect ]
                            in
                            ( { model
                                | page = Pathfinder
                                , pathfinder = pfn
                                , url = url
                                , navbarSubMenu = Nothing
                              }
                            , focusEffect
                                ++ (graphEffect
                                        |> List.map PathfinderEffect
                                   )
                            )

                    Route.Plugin ( pluginType, urlValue ) ->
                        let
                            ( new, outMsg, cmd ) =
                                Plugin.updateByUrl pluginType uc urlValue model.plugins
                        in
                        ( { model
                            | plugins = new
                            , page = Plugin pluginType
                            , url = url
                            , navbarSubMenu = Nothing
                          }
                        , [ PluginEffect cmd ]
                        )
                            |> updateByPluginOutMsg uc outMsg
            )
            (Route.parse routeConfig model.url
                -- in case url is invalid, assume root url
                |> Maybe.Extra.orElse (Just Route.Stats)
            )
        |> Maybe.map
            (mapSecond
                ((++)
                    (if uc.size == Nothing then
                        [ GetContentsElementEffect ]

                     else
                        []
                    )
                )
            )
        |> Maybe.withDefault (unparseableUrl url model)


{-| `Route.parse` said no.

At boot that is usually temporary rather than wrong: `Route.Pathfinder.parser` resolves
the network segment against `c.networks`, which comes from `model.stats`, so a deep link
like `/pathfinder/btc/address/...` cannot parse until the statistics response lands.
Rescheduling a moment later is the fix for that case.

Once the statistics have settled, though, a URL that does not parse never will, and
rescheduling it turns into a 50ms busy loop that no user action escapes -- which is what
a typo, or a link to a plugin namespace that has since been renamed, used to produce. So
retry only while the answer can still change; after that stay on the current page and say
so.

-}
unparseableUrl : Url -> Model key -> ( Model key, List Effect )
unparseableUrl url model =
    if RD.isLoading model.stats || RD.isNotAsked model.stats then
        ( model, [ PostponeUpdateByUrlEffect url ] )

    else
        let
            networks =
                model.stats
                    |> RD.map (.currencies >> List.map .name)
                    |> RD.withDefault []

            notification =
                case Route.unavailableNetwork { pathfinder = { networks = networks } } url of
                    Just network ->
                        Notification.errorDefault
                            (if model.config.liteNetworks then
                                "network-not-available"

                             else
                                "network-not-available-lite-off"
                            )
                            |> Notification.map (s_variables [ String.toUpper network ])

                    Nothing ->
                        Notification.errorDefault "unknown url"
                            |> Notification.map (s_variables [ url.path ])

            ( notifications, notificationEffects ) =
                Notification.add notification model.notifications
        in
        ( { model | notifications = notifications }
        , List.map NotificationEffect notificationEffects
        )


{-| Rate-limit headers are whole numbers by convention, but gateways may send
fractions (the reset as a TTL like "43.53"). Round up instead of failing:
a failed parse made the whole quota fall back to Unlimited.
-}
parseHeaderInt : String -> Maybe Int
parseHeaderInt s =
    let
        trimmed =
            String.trim s
    in
    case String.toInt trimmed of
        Just i ->
            Just i

        Nothing ->
            String.toFloat trimmed
                |> Maybe.map ceiling


updateRequestLimit : Dict String String -> UserModel -> UserModel
updateRequestLimit headers model =
    let
        get key =
            Dict.get key headers
                |> Maybe.andThen parseHeaderInt

        ( expiration, username, previousLimit ) =
            case model.auth of
                Authorized auth ->
                    ( auth.expiration, auth.username, Just auth.requestLimit )

                _ ->
                    ( Nothing, Nothing, Nothing )

        hasRateLimitHeaders =
            Dict.keys headers
                |> List.any
                    (\key ->
                        String.startsWith "ratelimit-" key
                            || String.startsWith "x-ratelimit-" key
                    )

        {- Headers are there but broken: a quota exists, we just cannot read
           it. Keep the last good value rather than flicker to "unknown".
        -}
        unreadable =
            case previousLimit of
                Just (Limited l) ->
                    Limited l

                _ ->
                    UnknownLimit

        limitInterval =
            if Dict.member "x-ratelimit-limit-minute" headers then
                Just Minute

            else if Dict.member "x-ratelimit-limit-hour" headers then
                Just Hour

            else if Dict.member "x-ratelimit-limit-day" headers then
                Just Day

            else if Dict.member "x-ratelimit-limit-month" headers then
                Just Month

            else
                Nothing
    in
    { model
        | auth =
            { requestLimit =
                Maybe.map4
                    (\limit remaining reset interval ->
                        Limited
                            { limit = limit
                            , remaining = remaining
                            , reset = reset
                            , interval = interval
                            }
                    )
                    (get "ratelimit-limit")
                    (get "ratelimit-remaining")
                    (get "ratelimit-reset")
                    limitInterval
                    |> Maybe.withDefault
                        (if hasRateLimitHeaders then
                            unreadable

                         else
                            Unlimited
                        )
            , expiration = expiration
            , username = username
            , loggingOut = False
            }
                |> Authorized
    }


{-| Tells the user that enter on `identifier` found nothing, and why that may
be. A toast rather than a dialog: it must not stand in the way of correcting
the input. Names the networks that were searched once the statistics are in,
so a hash from a network this instance does not serve reads as such and not
as a typo.
-}
notifyIdentifierNotFound : String -> Model key -> ( Model key, List Effect )
notifyIdentifierNotFound identifier model =
    let
        title =
            if Util.Data.looksLikeTxHash identifier then
                "transaction not found"

            else
                "address not found"

        networks =
            model.config.networks
                |> List.map (.name >> String.toUpper)
                |> String.join ", "

        message =
            if Util.Data.isMixedCaseBech32 (String.trim identifier) then
                "identifier-mixed-case"

            else if String.isEmpty networks then
                "identifier-not-found"

            else
                "identifier-not-found-on-networks"

        ( notifications, notificationEffects ) =
            Notification.errorDefault message
                |> Notification.map (s_title (Just title))
                |> Notification.map (s_variables [ identifier, networks ])
                |> Notification.map (s_showClose True)
                |> flip Notification.add model.notifications
    in
    ( { model | notifications = notifications }
    , List.map NotificationEffect notificationEffects
    )


handleResponse : Config -> Result ( Http.Error, Headers, Effect.Api.Effect Msg ) ( Headers, Msg ) -> Model key -> ( Model key, List Effect )
handleResponse uc result model =
    case result of
        Ok ( headers, message ) ->
            let
                shouldFetchMeExpiration =
                    Effect.Api.isUserEndpointConfigured
                        && (case model.user.auth of
                                Authorized _ ->
                                    False

                                _ ->
                                    True
                           )

                ( nextModel, nextEffects ) =
                    update
                        uc
                        message
                        { model
                            | user =
                                updateRequestLimit headers model.user
                                    |> s_hovercard Nothing
                        }
            in
            if shouldFetchMeExpiration then
                ( nextModel
                , ApiEffect (Effect.Api.GetMeEffect BrowserGotUserInfo)
                    :: nextEffects
                )

            else
                ( nextModel, nextEffects )

        Err ( _, _, Effect.Api.GetMeEffect _ ) ->
            n model

        Err ( BadStatus 401, headers, eff ) ->
            ( { model
                | user =
                    model.user
                        |> s_auth
                            (case model.user.auth of
                                Unauthorized _ effs ->
                                    Unauthorized False <| effs ++ [ eff ]

                                _ ->
                                    Unauthorized False [ eff ]
                            )
                        |> updateRequestLimit headers
              }
            , "userTool"
                |> Task.succeed
                |> Task.perform UserClickedUserIcon
                |> CmdEffect
                |> List.singleton
            )

        Err ( BadBody err, headers, eff ) ->
            case eff of
                Effect.Api.ListSupportedTokensEffect _ _ ->
                    { model | user = updateRequestLimit headers model.user }
                        |> n

                _ ->
                    let
                        ( notifications, notificationEffects ) =
                            Notification.addHttpError model.notifications Nothing (Http.BadBody err)
                    in
                    ( { model
                        | statusbar =
                            if err == Api.noExternalTransactions then
                                model.statusbar

                            else
                                Http.BadBody err
                                    |> Just
                                    |> Statusbar.add model.statusbar "error" []
                        , notifications = notifications
                        , user = updateRequestLimit headers model.user
                      }
                    , PortsConsoleEffect err
                        :: List.map NotificationEffect notificationEffects
                    )

        Err ( BadStatus 404, headers, eff ) ->
            case eff of
                Effect.Api.ListSupportedTokensEffect _ _ ->
                    { model | user = updateRequestLimit headers model.user }
                        |> n

                Effect.Api.GetCapabilitiesEffect _ ->
                    { model | user = updateRequestLimit headers model.user }
                        |> n

                _ ->
                    { model | user = updateRequestLimit headers model.user }
                        |> n

        Err ( BadStatus _, headers, _ ) ->
            { model | user = updateRequestLimit headers model.user }
                |> n

        Err _ ->
            n model


clearSearch : Model key -> ( Model key, List Effect )
clearSearch model =
    let
        new =
            Plugin.clearSearch model.plugins

        pf =
            model.pathfinder
    in
    { model
        | search = Search.clear model.search
        , plugins = new
        , pathfinder = { pf | search = Search.clear pf.search }
    }
        |> n


{-| `graphName`, if given and not blank, replaces the name stored in the graph
data; a user-opened file keeps the name it was saved with.
-}
deserialize : Config -> Maybe String -> String -> Value -> Model key -> ( Model key, List Effect )
deserialize uc graphName filename data model =
    Pathfinder.deserialize data
        |> Result.map
            (\deser ->
                let
                    ( pathfinder, pathfinderEffects ) =
                        Pathfinder.fromDeserialized uc
                            (case graphName |> Maybe.map String.trim of
                                Just name ->
                                    if String.isEmpty name then
                                        deser

                                    else
                                        { deser | name = name }

                                Nothing ->
                                    deser
                            )
                            model.pathfinder

                    -- one notice naming the networks the load left unfetched,
                    -- instead of a generic error toast per 403
                    unservedNetworks =
                        (deser.addresses ++ deser.txs)
                            |> List.map (.id >> PathfinderId.network)
                            |> List.Extra.unique
                            |> List.filter (Config.Update.networkServed uc >> not)
                            |> List.map String.toUpper

                    ( notifications, notificationEffects ) =
                        if List.isEmpty unservedNetworks then
                            ( model.notifications, [] )

                        else
                            Notification.add
                                ((if model.config.liteNetworks then
                                    "gs-file-networks-not-on-account"

                                  else
                                    "gs-file-networks-lite-off"
                                 )
                                    |> Notification.infoDefault
                                    |> Notification.map
                                        (s_title (Just "gs-file-networks-title")
                                            >> s_variables [ String.join ", " unservedNetworks ]
                                        )
                                )
                                model.notifications
                in
                ( { model
                    | pathfinder = pathfinder
                    , page = Pathfinder
                    , notifications = notifications
                  }
                , List.map PathfinderEffect pathfinderEffects
                    ++ List.map NotificationEffect notificationEffects
                )
            )
        |> Result.Extra.unpack
            (\err ->
                if Pathfinder.isLegacyPf1GsFile data then
                    let
                        ( notifications, notificationEffects ) =
                            Notification.add
                                (Notification.infoDefault "pf1_gs_file_not_supported"
                                    |> Notification.map (s_title (Just "pf1_retired_title"))
                                )
                                model.notifications
                    in
                    ( { model | notifications = notifications }
                    , List.map NotificationEffect notificationEffects
                    )

                else
                    let
                        httpError =
                            (case err of
                                Json.Decode.Failure message _ ->
                                    message

                                _ ->
                                    "could not read"
                            )
                                |> Http.BadBody

                        ( notifications, notificationEffects ) =
                            Notification.addHttpError model.notifications Nothing httpError
                    in
                    ( { model
                        | statusbar =
                            httpError
                                |> Just
                                |> Statusbar.add model.statusbar filename []
                        , notifications = notifications
                      }
                    , (Json.Decode.errorToString err
                        |> Ports.console
                        |> CmdEffect
                      )
                        :: List.map NotificationEffect notificationEffects
                    )
            )
            identity


updatePlugins : Config -> Plugin.Msg -> Model key -> ( Model key, List Effect )
updatePlugins uc msg model =
    let
        ( new, outMsg, cmd ) =
            Plugin.update uc msg model.plugins
    in
    ( { model
        | plugins = new
      }
    , [ PluginEffect cmd ]
    )
        |> updateByPluginOutMsg uc outMsg


updateSize : Int -> Int -> { a | size : Maybe BBox } -> { a | size : Maybe BBox }
updateSize w h model =
    { model
        | size =
            model.size
                |> Maybe.map
                    (\size ->
                        { size
                            | width = size.width + toFloat w
                            , height = size.height + toFloat h
                        }
                    )
    }


toggleShowDatesInUserLocale : Model key -> ( Model key, List Effect )
toggleShowDatesInUserLocale m =
    let
        nm =
            m |> s_config (m.config |> s_showDatesInUserLocale (not m.config.showDatesInUserLocale))

        utcLocale =
            Locale.changeTimeZone Time.utc nm.config.locale

        mwUTCtz =
            nm |> s_config (nm.config |> s_locale utcLocale)
    in
    if nm.config.showDatesInUserLocale then
        ( nm, LocaleEffect (Locale.GetTimezoneEffect LocaleMsg.BrowserSentTimezone) |> List.singleton )

    else
        ( mwUTCtz, saveUserSettings mwUTCtz |> List.singleton )


toggleSnapToGrid : Model key -> ( Model key, List Effect )
toggleSnapToGrid m =
    let
        nm =
            not m.pathfinder.config.snapToGrid
                |> flip s_snapToGrid m.pathfinder.config
                |> flip s_config m.pathfinder
                |> flip s_pathfinder m
    in
    ( nm, saveUserSettings nm |> List.singleton )


toggleShowTimeZoneOffset : Model key -> ( Model key, List Effect )
toggleShowTimeZoneOffset m =
    let
        nm =
            m |> s_config (m.config |> s_showTimeZoneOffset (not m.config.showTimeZoneOffset))
    in
    ( nm, saveUserSettings nm |> List.singleton )


toggleHighlightClusterFriends : Model key -> ( Model key, List Effect )
toggleHighlightClusterFriends m =
    let
        nm =
            not m.pathfinder.config.highlightClusterFriends
                |> flip s_highlightClusterFriends m.pathfinder.config
                |> flip s_config m.pathfinder
                |> flip s_pathfinder m
    in
    ( nm, saveUserSettings nm |> List.singleton )


toggleAvoidOverlapingNodes : Model key -> ( Model key, List Effect )
toggleAvoidOverlapingNodes m =
    let
        nm =
            not m.pathfinder.config.avoidOverlapingNodes
                |> flip s_avoidOverlapingNodes m.pathfinder.config
                |> flip s_config m.pathfinder
                |> flip s_pathfinder m
    in
    ( nm, saveUserSettings nm |> List.singleton )


togglShowTimestampOnTxEdge : Model key -> ( Model key, List Effect )
togglShowTimestampOnTxEdge m =
    let
        nm =
            m |> s_config (m.config |> s_showTimestampOnTxEdge (not m.config.showTimestampOnTxEdge))
    in
    ( nm, saveUserSettings nm |> List.singleton )


saveUserSettings : Model key -> Effect
saveUserSettings =
    SaveUserSettingsEffect << Model.userSettingsFromMainModel


{-| Copy recentSearches from model.search into model.pathfinder.search so both
search instances share a single list.
-}
syncRecentsToPathfinder : Model key -> Model key
syncRecentsToPathfinder model =
    let
        pf =
            model.pathfinder

        pfSearch =
            pf.search
    in
    { model
        | pathfinder =
            { pf | search = { pfSearch | recentSearches = model.search.recentSearches } }
    }


{-| Copy recentSearches from model.pathfinder.search into model.search (the inverse).
-}
syncRecentsFromPathfinder : Model key -> Model key
syncRecentsFromPathfinder model =
    let
        s =
            model.search
    in
    { model | search = { s | recentSearches = model.pathfinder.search.recentSearches } }


fetchClusterTagsEffect : PathfinderId.Id -> Model.Pathfinder.Model -> List Effect
fetchClusterTagsEffect id pathfinderModel =
    pathfinderModel.network.addresses
        |> Dict.get id
        |> Maybe.andThen (.data >> RD.toMaybe)
        |> Maybe.map
            (\addr ->
                Effect.Api.GetEntityAddressTagsEffect
                    { currency = PathfinderId.network id
                    , entity = Util.Data.addressCluster addr
                    , pagesize = TagsTable.pagesize
                    , nextpage = Nothing
                    }
                    (\tags -> PathfinderMsg (Pathfinder.UserGotClusterTagsForDialog id tags))
                    |> ApiEffect
            )
        |> Maybe.map List.singleton
        |> Maybe.withDefault []


addressTagsFilter : Table.Filter Api.Data.AddressTag
addressTagsFilter =
    { search = \_ _ -> True
    , filter = always True
    }


clusterTagsFilter : PathfinderId.Id -> Table.Filter Api.Data.AddressTag
clusterTagsFilter _ =
    { search = \_ _ -> True
    , filter = always True
    }


addressTagsInfiniteTableConfig : PathfinderId.Id -> InfiniteTable.Config String (Effect.Api.Effect Msg)
addressTagsInfiniteTableConfig id =
    let
        fetchFn =
            \_ pagesize nextpage ->
                Effect.Api.GetAddressTagsEffect
                    { currency = PathfinderId.network id
                    , address = PathfinderId.id id
                    , pagesize = pagesize
                    , nextpage = nextpage
                    , includeBestClusterTag = True
                    }
                    (\tags -> PathfinderMsg (Pathfinder.UserGotMoreAddressTagsForDialog id tags))
    in
    InfiniteTable.config
        |> InfiniteTable.withFetch fetchFn
        |> InfiniteTable.withAbort Effect.Api.CancelEffect Effect.Api.effectToTracker
        |> InfiniteTable.setTriggerOffset 100


actorTagsInfiniteTableConfig : String -> InfiniteTable.Config String (Effect.Api.Effect Msg)
actorTagsInfiniteTableConfig actorId =
    let
        fetchFn =
            \_ pagesize nextpage ->
                Effect.Api.GetActorTagsEffect
                    { actorId = actorId
                    , pagesize = pagesize
                    , nextpage = nextpage
                    }
                    (BrowserGotActorTagsForDialog actorId)
    in
    InfiniteTable.config
        |> InfiniteTable.withFetch fetchFn
        |> InfiniteTable.withAbort Effect.Api.CancelEffect Effect.Api.effectToTracker
        |> InfiniteTable.setTriggerOffset 100


clusterTagsInfiniteTableConfig : PathfinderId.Id -> Model.Pathfinder.Model -> InfiniteTable.Config String (Effect.Api.Effect Msg)
clusterTagsInfiniteTableConfig id pathfinderModel =
    let
        entity =
            pathfinderModel.network.addresses
                |> Dict.get id
                |> Maybe.andThen (.data >> RD.toMaybe)
                |> Maybe.map Util.Data.addressCluster
                |> Maybe.withDefault 0

        fetchFn =
            \_ pagesize nextpage ->
                Effect.Api.GetEntityAddressTagsEffect
                    { currency = PathfinderId.network id
                    , entity = entity
                    , pagesize = pagesize
                    , nextpage = nextpage
                    }
                    (\tags -> PathfinderMsg (Pathfinder.UserGotMoreClusterTagsForDialog id tags))
    in
    InfiniteTable.config
        |> InfiniteTable.withFetch fetchFn
        |> InfiniteTable.withAbort Effect.Api.CancelEffect Effect.Api.effectToTracker
        |> InfiniteTable.setTriggerOffset 100
