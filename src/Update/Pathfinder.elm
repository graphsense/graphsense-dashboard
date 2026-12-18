module Update.Pathfinder exposing (continueImageExport, deserialize, endExportRendering, fetchTagSummaryForId, finishImageExport, fromDeserialized, isLegacyPf1GsFile, isOutputLegOf, multiSearch, resultLineToRoute, update, updateByExportMsg, updateByPluginOutMsg, updateByRoute)

import Animation as A
import Api.Data
import Api.Request.Addresses
import AssocList
import Basics.Extra exposing (flip)
import Browser.Dom as Dom
import Components.ExportCSV as ExportCSV
import Components.InfiniteTable as InfiniteTable
import Components.Tooltip as Tooltip
import Components.TransactionFilter as TransactionFilter
import Config.Pathfinder exposing (HideForExport(..), TracingMode(..), autoLinkContractAddresses, bulkFetchSizeForExportSize, nodeXOffset, nodeYOffset)
import Config.Update as Update
import Css.Pathfinder exposing (searchBoxMinWidth)
import Decode.Pathfinder1
import Dict exposing (Dict)
import Effect.Api as Api exposing (Effect(..))
import Effect.Pathfinder as Pathfinder exposing (Effect(..))
import Effect.Search
import Encode.Pathfinder as Pathfinder
import Hovercard
import Init.Graph.History as History
import Init.Graph.Transform as Transform
import Init.Pathfinder as Pathfinder
import Init.Pathfinder.AddressDetails as AddressDetails
import Init.Pathfinder.AggEdge as AggEdge
import Init.Pathfinder.ConversionDetails as ConversionDetails
import Init.Pathfinder.Id as Id
import Init.Pathfinder.Network as Network
import Init.Pathfinder.RelationDetails as RelationDetails
import Init.Pathfinder.Table.TagsTable as TagsTable
import Init.Pathfinder.Tx exposing (normalizeUtxo)
import Init.Pathfinder.TxDetails as TxDetails
import Json.Decode
import List.Extra
import Log
import Maybe.Extra
import Model.Dialog as Dialog
import Model.Direction as Direction exposing (Direction(..))
import Model.Graph exposing (Dragging(..))
import Model.Graph.Coords exposing (BBox, isInBBox, relativeToGraphZero)
import Model.Graph.History as History
import Model.Graph.Transform as Transform
import Model.Locale as Locale
import Model.NetworkCapabilities as NetworkCapabilities
import Model.Notification as Notification
import Model.Pathfinder exposing (..)
import Model.Pathfinder.Address as Address exposing (Address, Txs(..), expandHandleAllowed, getAddressType, getTxs, txsSetter)
import Model.Pathfinder.AddressDetails as AddressDetails
import Model.Pathfinder.CheckingNeighbors as CheckingNeighbors
import Model.Pathfinder.Colors as Colors
import Model.Pathfinder.ContextMenu as ContextMenu
import Model.Pathfinder.ConversionEdge as ConversionEdge
import Model.Pathfinder.Deserialize exposing (Deserialized, Deserializing)
import Model.Pathfinder.Error exposing (Error(..), InfoError(..))
import Model.Pathfinder.Focus as Focus
import Model.Pathfinder.GraphFilter as GraphFilter
import Model.Pathfinder.History.Entry as Entry
import Model.Pathfinder.Id as Id exposing (Id, TxsFilterId(..))
import Model.Pathfinder.Network as Network exposing (FindPosition(..), Network)
import Model.Pathfinder.Overview as Overview
import Model.Pathfinder.RelationDetails as RelationDetails
import Model.Pathfinder.SearchBox as OnGraphSearch
import Model.Pathfinder.Selection exposing (MultiSelectOptions(..), Selection(..))
import Model.Pathfinder.Table.TransactionTable as TransactionTable
import Model.Pathfinder.Tools exposing (PointerTool(..), ToolbarHovercardType(..), toolbarHovercardTypeToId)
import Model.Pathfinder.Tx as Tx exposing (Io, Tx)
import Model.Search as Search
import Model.Tx as GTx exposing (parseTxIdentifier)
import Msg.ExportDialog as ExportDialog
import Msg.Pathfinder
    exposing
        ( AddingTxConfig
        , DisplaySettingsMsg(..)
        , Msg(..)
        , OutMsg(..)
        , OverlayWindows(..)
        )
import Msg.Pathfinder.AddressDetails as AddressDetails
import Msg.Pathfinder.ConversionDetails as ConversionDetails
import Msg.Pathfinder.GraphFilter as GraphFilterMsg
import Msg.Pathfinder.Overview as OverviewMsg
import Msg.Pathfinder.RelationDetails as RelationDetails
import Msg.Pathfinder.SearchBox as OnGraphSearchMsg
import Msg.Pathfinder.TxDetails as TxDetails
import Msg.Search as Search
import Number.Bounded exposing (value)
import Plugin.Msg as Plugin
import Plugin.Update as Plugin
import PluginInterface.Msg as PluginInterface
import Ports
import Process
import RecordSetter exposing (..)
import RemoteData exposing (RemoteData(..))
import Route as GlobalRoute
import Route.Pathfinder as Route exposing (AddressHopType(..), PathHopType(..), Route)
import Set exposing (..)
import Task
import Theme.Colors as Colors
import Time
import Tuple exposing (first, mapFirst, mapSecond, pair, second)
import Tuple2 exposing (pairTo)
import Update.Graph.Coords exposing (draggingToClick)
import Update.Graph.History as History
import Update.Graph.Transform as Transform
import Update.Pathfinder.Address as PathfinderAddress
import Update.Pathfinder.AddressDetails as AddressDetails
import Update.Pathfinder.AggEdge as AggEdge
import Update.Pathfinder.ConversionDetails as ConversionDetails
import Update.Pathfinder.GraphFilter as GraphFilterUpdate
import Update.Pathfinder.Network as Network exposing (ingestAddresses, ingestAggEdges, ingestTxs)
import Update.Pathfinder.Node as Node
import Update.Pathfinder.RelationDetails as RelationDetails
import Update.Pathfinder.SearchBox as OnGraphSearchUpdate
import Update.Pathfinder.TxDetails as TxDetails
import Update.Pathfinder.WorkflowNextTxByTime as WorkflowNextTxByTime
import Update.Pathfinder.WorkflowNextUtxoTx as WorkflowNextUtxoTx
import Update.Search as Search
import Util exposing (and, n)
import Util.Annotations as Annotations
import Util.Csv
import Util.Data as Data
import Util.EventualMessages as EventualMessages
import Util.Pathfinder.History as History
import Util.Pathfinder.ListTag as ListTag
import Util.Pathfinder.Shortcuts as Shortcuts
import Util.Pathfinder.TagSummary as TagSummary
import Util.TooltipType exposing (TooltipType)
import View.Locale as Locale exposing (makeGraphFilename)
import View.Pathfinder exposing (originShiftX)
import View.Pathfinder.ConversionEdge as ConversionEdgeView
import Workflow


zoomFactor : Float
zoomFactor =
    0.5


relatedAddressesPageSize : Int
relatedAddressesPageSize =
    100


getTagsummary : HavingTags -> Maybe Api.Data.TagSummary
getTagsummary ht =
    case ht of
        HasTagSummaryWithCluster ts ->
            Just ts

        HasTagSummaryWithoutCluster ts ->
            Just ts

        HasTagSummaryOnlyWithCluster ts ->
            Just ts

        HasTagSummaries { withCluster } ->
            Just withCluster

        _ ->
            Nothing


dispatchEventualMessages : Model -> ( Model, List Effect )
dispatchEventualMessages model =
    let
        ( updatedModel, cmds ) =
            EventualMessages.dispatchMessages model.network model.eventualMessages
    in
    ( { model | eventualMessages = updatedModel }
    , cmds |> Maybe.map (CmdEffect >> List.singleton) |> Maybe.withDefault []
    )


panToId : Update.Config -> Id -> Model -> ( Model, List Effect )
panToId uc id model =
    case matchCoords id model.network of
        Just ( x, y ) ->
            let
                move =
                    uc.size
                        |> Maybe.map (\s -> Transform.politeMove { width = s.width, height = s.height })
                        |> Maybe.withDefault Transform.move

                transform =
                    move
                        { x = x * unit
                        , y = y * unit
                        , z = Transform.getCurrent model.transform |> .z
                        }
                        model.transform
            in
            n { model | transform = transform }

        Nothing ->
            n model


panToCurrentMatch : Update.Config -> Maybe Id -> Model -> ( Model, List Effect )
panToCurrentMatch uc previousMatch model =
    case OnGraphSearch.currentMatch model.onGraphSearch of
        Just id ->
            if previousMatch == Just id then
                n model

            else
                panToId uc id model

        Nothing ->
            n model


matchCoords : Id -> Network -> Maybe ( Float, Float )
matchCoords id network =
    case Dict.get id network.addresses of
        Just a ->
            Just ( a.x + a.dx, A.getTo a.y + a.dy )

        Nothing ->
            Dict.get id network.txs
                |> Maybe.map (\t -> ( t.x + t.dx, A.getTo t.y + t.dy ))


update : Update.Config -> Msg -> Model -> ( Model, List Effect, List OutMsg )
update uc msg model =
    let
        ( updated, effects ) =
            model
                |> pushHistory msg
                |> and (updateByMsg uc msg)
                |> and syncUrl
                |> and (syncSidePanel uc)
                |> and dispatchEventualMessages
                |> and refreshSearchMatches
                |> and (refreshHighlighting uc model)
                |> and (closeSearchOnNodeClick msg)
                |> and (closeTooltip msg)
    in
    ( updated, effects, appLevelOutMsgs msg model )


{-| Re-run the whole update pipeline for a message the Pathfinder raises itself.

`updateByMsg` has no channel for `OutMsg`, so anything the inner message wanted from
the application shell would be dropped here. That is safe only while such messages
return `[]` from `appLevelOutMsgs` -- check there before dispatching a new one this
way. If it does need the shell, emit the `OutMsg` for the _outer_ message instead.

-}
updateInternally : Update.Config -> Msg -> Model -> ( Model, List Effect )
updateInternally uc msg model =
    let
        ( updated, effects, _ ) =
            update uc msg model
    in
    ( updated, effects )


{-| The actor dialog right away when the actor is loaded; otherwise
`UserClickedActor` fetches it and `BrowserGotActorForDialog` opens it.
-}
actorDialog : String -> Model -> List OutMsg
actorDialog actorId model =
    Dict.get actorId model.actors
        |> Maybe.map (ShowActorDialog >> List.singleton)
        |> Maybe.withDefault []


{-| The one place that decides which messages also need the application shell.

Read on the _incoming_ model, deliberately: the only decisions that inspect state
are `UserClickedRestart`, which asks whether there is unsaved work to warn about,
and `UserClickedActor`, which opens the dialog at once if the actor is loaded.
Everything else is a classification of the message itself, and the shell reads the
already-updated model when it handles the result -- `OpenTagsListDialog` in
particular depends on the tag summaries `updateByMsg` just stored.

Adding a branch here is the _only_ thing needed to reach the shell. Nothing has to
change in `Update.elm` beyond handling the new `OutMsg`, and `updateByMsg` still
runs for the message either way.

-}
appLevelOutMsgs : Msg -> Model -> List OutMsg
appLevelOutMsgs msg model =
    case msg of
        UserClickedShowLegend ->
            [ ShowLegendDialog ]

        UserClickedShowShortcuts ->
            [ ShowShortcutsDialog ]

        UserClickedActor actorId ->
            actorDialog actorId model

        AddressDetailsMsg _ (AddressDetails.UserClickedActor actorId) ->
            actorDialog actorId model

        BrowserGotActorForDialog _ actor ->
            [ ShowActorDialog actor ]

        UserClickedRestart ->
            if model.isDirty then
                [ ConfirmRestart ]

            else
                [ Restart ]

        UserClickedRestartYes ->
            [ Restart ]

        UserClickedToggleTracingMode ->
            [ SaveUserSettings ]

        ChangedDisplaySettingsMsg dsm ->
            [ ChangedDisplaySettings dsm ]

        UserGotDataForTagsListDialog id tags ->
            [ OpenTagsListDialog id tags ]

        UserGotClusterTagsForDialog id tags ->
            [ SetClusterTagsInDialog id tags ]

        UserGotMoreAddressTagsForDialog id tags ->
            [ AppendAddressTagsInDialog id tags ]

        UserGotMoreClusterTagsForDialog id tags ->
            [ AppendClusterTagsInDialog id tags ]

        UserOpensDialogWindow (AddTags id) ->
            [ OpenAddTagDialog id ]

        UserClickedExportGraph time ->
            [ OpenExportDialog time ]

        InternalExportGraphTxsCompleted ->
            [ CloseExportDialog ]

        UserReleasedEscape ->
            [ CloseTopmostOverlay ]

        BrowserGotConversions _ _ conversions ->
            conversions |> List.concatMap conversionAssetRegistrations

        SearchMsg Search.UserClicksResultLine ->
            let
                query =
                    Search.query model.search
            in
            if Search.selectedValue model.search == Nothing && not (Search.isMultiIdentifierInput query) && Search.hasNoResults model.search then
                [ IdentifierNotFound query ]

            else
                []

        _ ->
            []


{-| Swap legs carry backend-curated symbol/decimals; register them by contract
so the formatter labels and scales the leg.
-}
conversionAssetRegistrations : Api.Data.ExternalConversion -> List OutMsg
conversionAssetRegistrations c =
    let
        reg network asset symbol decimals =
            if asset == ConversionEdge.nativeAsset then
                []

            else
                case ( symbol, decimals ) of
                    ( Just s, Just d ) ->
                        [ RegisterConversionAsset network
                            { contractAddress = Just asset
                            , decimals = d
                            , pegCurrency = Nothing
                            , ticker = s
                            }
                        ]

                    _ ->
                        []

        -- a bridge drawn from its row names a token outside the registry by
        -- its contract, never by a symbol the row may carry
        regLeg supported network asset symbol decimals =
            if ConversionEdge.drawsFromRow c && not supported then
                []

            else
                reg network asset symbol decimals
    in
    regLeg c.fromIsSupportedAsset c.fromNetwork c.fromAsset c.fromAssetSymbol c.fromAssetDecimals
        ++ regLeg c.toIsSupportedAsset c.toNetwork c.toAsset c.toAssetSymbol c.toAssetDecimals


refreshSearchMatches : Model -> ( Model, List Effect )
refreshSearchMatches model =
    n { model | onGraphSearch = OnGraphSearchUpdate.refreshMatches (searchContext model) model.onGraphSearch }


openToolbarHovercard : ToolbarHovercardType -> Model -> ( Model, List Effect )
openToolbarHovercard hovercardType model =
    toolbarHovercardTypeToId hovercardType
        |> Hovercard.init
        |> mapFirst (\hcm -> model |> s_toolbarHovercard (Just ( hovercardType, hcm )))
        |> mapSecond
            (Cmd.map
                ToolbarHovercardMsg
                >> CmdEffect
                >> List.singleton
            )


{-| Rebuild `model.highlighting` from the search and the filters. Replaced only
when it changed, so the lazily rendered graph layers keep their memoization.

`before` is the model before the message: transactions (or aggregated edges)
it did not have and that the filters hide at once get a notification, so an
expand that seems to do nothing explains itself.

-}
refreshHighlighting : Update.Config -> Model -> Model -> ( Model, List Effect )
refreshHighlighting uc before model =
    let
        filterConfig =
            { fiatCode = uc.preferredFiatCurrency
            , tracingMode = model.config.tracingMode
            }

        -- no filter, nothing to compare: `apply` returns at once
        inputs =
            if GraphFilter.isActive model.graphFilter then
                Just (GraphFilter.inputs filterConfig model.graphFilter model.network)

            else
                Nothing

        next =
            { search = searchHighlight model
            , filter =
                if inputs /= Nothing && inputs == model.filterInputs then
                    model.highlighting.filter

                else
                    GraphFilter.apply filterConfig model.graphFilter model.network
            , showHidden = model.graphFilter.showHiddenGrey
            , focus = Nothing
            }

        newlyHidden =
            if model.graphFilter /= before.graphFilter then
                0

            else
                (Set.toList next.filter.hiddenTxs
                    |> List.filter (\id -> not (Dict.member id before.network.txs))
                    |> List.length
                )
                    + (Set.toList next.filter.hiddenAggEdges
                        |> List.filter (\key -> not (Dict.member key before.network.aggEdges))
                        |> List.length
                      )

        notice =
            if newlyHidden == 0 then
                []

            else
                [ -- design notes 2026-12-01: the second line names the
                  -- filter when only one is on
                  (case ( model.graphFilter.hideTiny, model.graphFilter.period /= Nothing, not (Set.isEmpty model.graphFilter.excludedAssets) ) of
                    ( False, True, False ) ->
                        "Check the time filter."

                    ( True, False, False ) ->
                        "Check the value filter."

                    ( False, False, True ) ->
                        "Check the asset filter."

                    _ ->
                        "Check your filters."
                  )
                    |> Notification.infoDefault
                    |> Notification.map
                        (s_title
                            (Just
                                (if newlyHidden == 1 then
                                    "1 new transaction is hidden"

                                 else
                                    "{0} new transactions are hidden"
                                )
                            )
                        )
                    |> Notification.map (s_variables [ String.fromInt newlyHidden ])
                    |> Notification.map (s_isEphemeral True)
                    |> Notification.map (s_showClose False)
                    |> ShowNotificationEffect
                ]

        focusInputs =
            model.focus
                |> Maybe.map (\f -> Focus.inputs model.config.tracingMode next.filter f model.network)

        nextWithFocus =
            { next
                | focus =
                    case ( model.focus, focusInputs ) of
                        ( Just f, Just fi ) ->
                            if Just fi == model.focusInputs then
                                model.highlighting.focus

                            else
                                Focus.apply model.config.tracingMode next.filter f model.network

                        _ ->
                            Nothing
            }
    in
    ( if nextWithFocus == model.highlighting then
        { model | filterInputs = inputs, focusInputs = focusInputs }

      else
        { model | highlighting = nextWithFocus, filterInputs = inputs, focusInputs = focusInputs }
            |> dropHiddenFromSelection nextWithFocus.filter
    , notice
    )


{-| The nodes focus mode starts from: the selected addresses and
transactions; an aggregated edge stands for its two ends.
-}
focusAnchors : Model -> List Id
focusAnchors model =
    case model.selection of
        SelectedAddress id ->
            [ id ]

        SelectedTx id ->
            [ id ]

        SelectedAggEdge ( a, b ) ->
            [ a, b ]

        MultiSelect items ->
            items
                |> List.map
                    (\item ->
                        case item of
                            MSelectedAddress id ->
                                id

                            MSelectedTx id ->
                                id
                    )

        _ ->
            []


{-| Focus on the selection; with focus on, F on the same selection leaves it,
on another moves the focus there.
-}
toggleFocus : Model -> Model
toggleFocus model =
    case model.focus of
        Just f ->
            if f.anchors == focusAnchors model || List.isEmpty (focusAnchors model) then
                { model | focus = Nothing }

            else
                startFocus model

        Nothing ->
            startFocus model


startFocus : Model -> Model
startFocus model =
    case focusAnchors model of
        [] ->
            model

        anchors ->
            { model
                | focus =
                    Just
                        { anchors = anchors
                        , afterArrival =
                            model.focus
                                |> Maybe.map .afterArrival
                                |> Maybe.withDefault False
                        }
            }


{-| What the graph highlights for search.

The on-graph search (Ctrl+F) while it has a query, as before: matches
highlighted, everything else greyed, also when nothing matches.

Otherwise the main search bar, while its dropdown is open: nodes already on
the graph that match the query are highlighted and the rest greyed, but only
when something matches. A query that matches nothing on the graph is usually
an address to add, so it greys out nothing.

-}
searchHighlight : Model -> OnGraphSearch.Model
searchHighlight model =
    let
        ctrlF =
            model.onGraphSearch

        mainQuery =
            Search.query model.search |> String.trim

        base =
            OnGraphSearch.empty
    in
    if ctrlF.visible && not (String.isEmpty (String.trim ctrlF.query)) then
        ctrlF

    else if model.search.visible && not (String.isEmpty mainQuery) then
        case OnGraphSearchUpdate.matchesFor (searchContext model) mainQuery of
            [] ->
                base

            matches ->
                { base | visible = True, query = mainQuery, matches = matches, matchSet = Set.fromList matches }

    else
        base


{-| Takes what the filters hide out of the selection, so no details panel or
selection toolbar points at something that is not on the graph.
-}
dropHiddenFromSelection : GraphFilter.Result -> Model -> Model
dropHiddenFromSelection hidden model =
    let
        isHidden o =
            case o of
                MSelectedAddress a ->
                    Set.member a hidden.hiddenAddresses

                MSelectedTx t ->
                    Set.member t hidden.hiddenTxs

        unselectOne o nw =
            case o of
                MSelectedAddress a ->
                    unselectAddress a nw

                MSelectedTx t ->
                    Network.updateTx t (s_selected False) nw

        clear =
            unselect model |> Tuple.first
    in
    case model.selection of
        SelectedAddress a ->
            if isHidden (MSelectedAddress a) then
                clear

            else
                model

        SelectedTx t ->
            if isHidden (MSelectedTx t) then
                clear

            else
                model

        MultiSelect opts ->
            case List.partition isHidden opts of
                ( [], _ ) ->
                    model

                ( _, [] ) ->
                    clear

                ( gone, kept ) ->
                    { model
                        | selection = MultiSelect kept
                        , network = List.foldl unselectOne model.network gone
                    }

        _ ->
            model


searchContext : Model -> OnGraphSearchUpdate.Context
searchContext model =
    { network = model.network
    , annotations = model.annotations
    , tagSummaries = model.tagSummaries
    }


closeSearchOnNodeClick : Msg -> Model -> ( Model, List Effect )
closeSearchOnNodeClick msg model =
    let
        isNodeClick =
            case msg of
                UserClickedAddress _ ->
                    True

                UserClickedTx _ ->
                    True

                UserClickedCrosschainAddress _ ->
                    True

                UserClickedAggEdge _ ->
                    True

                UserClickedConversionEdge _ _ ->
                    True

                _ ->
                    False
    in
    if isNodeClick && model.onGraphSearch.visible then
        n { model | onGraphSearch = OnGraphSearchUpdate.close }

    else
        n model


closeTooltip : Msg -> Model -> ( Model, List Effect )
closeTooltip msg model =
    case msg of
        TooltipMsg _ ->
            n model

        _ ->
            if isTableScrollMsg msg then
                -- Virtual scrolling can detach a tooltip's trigger row before
                -- its mouseleave fires, leaving the tooltip stuck open. Force a
                -- real close when an in-table scroll happens.
                handleTooltipMsg Tooltip.CloseTooltip model

            else
                Tooltip.close model.tooltip
                    |> mapFirst (flip s_tooltip model)
                    |> mapSecond (List.map TooltipEffect)


isTableScrollMsg : Msg -> Bool
isTableScrollMsg msg =
    case msg of
        AddressDetailsMsg _ (AddressDetails.TransactionsTableSubTableMsg im) ->
            InfiniteTable.isScrolling im

        AddressDetailsMsg _ (AddressDetails.NeighborsTableSubTableMsg _ im) ->
            InfiniteTable.isScrolling im

        AddressDetailsMsg _ (AddressDetails.RelatedAddressesTableSubTableMsg im) ->
            InfiniteTable.isScrolling im

        _ ->
            False


syncUrl : Model -> ( Model, List Effect )
syncUrl model =
    let
        route =
            case model.details of
                Just (AddressDetails id ad) ->
                    let
                        filter =
                            if not ad.transactionsTableOpen then
                                Nothing

                            else
                                case ad.txs of
                                    NotAsked ->
                                        Nothing

                                    Failure _ ->
                                        Nothing

                                    Loading ->
                                        { fromDate = Nothing
                                        , toDate = Nothing
                                        }
                                            |> Just

                                    Success txs ->
                                        txs.filter
                                            |> TransactionFilter.getSettings
                                            |> TransactionFilter.getDateRange
                                            |> Maybe.map
                                                (\( fromDate, toDate ) ->
                                                    { fromDate = fromDate
                                                    , toDate = toDate
                                                    }
                                                )
                    in
                    Route.addressRouteWithFilter
                        { network = Id.network id
                        , address = Id.id id
                        , filter = filter
                        }

                _ ->
                    case model.selection of
                        NoSelection ->
                            Route.Root

                        _ ->
                            model.route
    in
    ( { model | route = route }
    , if model.route /= route then
        route
            |> NavPushRouteEffect
            |> List.singleton

      else
        []
    )


syncSidePanel : Update.Config -> Model -> ( Model, List Effect )
syncSidePanel uc model =
    let
        -- A node of a network the statistics no longer list (lite-networks
        -- setting off, or the account lacks the currency role) gets NO details
        -- panel: building one refetches the address, which 403s, and `syncUrl`
        -- would then push a route the router cannot resolve ("Unknown URL").
        -- The node stays selectable, so it can still be moved or deleted.
        makeAddressDetails aid =
            if not (Update.networkServed uc (Id.network aid)) then
                Nothing

            else
                Dict.get aid model.network.addresses
                    |> Maybe.map (AddressDetails.init (supports NetworkCapabilities.Relations (Id.network aid) model) (AssocList.get (TxsFilterAddress aid) model.txsFilters))
                    |> Maybe.map (AddressDetails aid)

        makeTxDetails tid =
            let
                assets =
                    uc.locale
                        |> flip Locale.getTokenTickers (Id.network tid)

                txsFilter =
                    AssocList.get (TxsFilterTx tid) model.txsFilters
            in
            if not (Update.networkServed uc (Id.network tid)) then
                Nothing

            else
                Dict.get tid model.network.txs
                    |> Maybe.map (TxDetails.init txsFilter assets >> TxDetails tid)

        makeRelationDetails rid =
            Dict.get rid model.network.aggEdges
                |> Maybe.andThen
                    (\aggEdge ->
                        let
                            a =
                                Tuple.first rid

                            b =
                                Tuple.second rid

                            addrA =
                                Dict.get a model.network.addresses

                            addrB =
                                Dict.get b model.network.addresses

                            maybeAr1 =
                                addrA
                                    |> Maybe.andThen Address.getActivityRangeAddress
                                    |> Maybe.map (Tuple.mapBoth Time.posixToMillis Time.posixToMillis)

                            maybeAr2 =
                                addrB
                                    |> Maybe.andThen Address.getActivityRangeAddress
                                    |> Maybe.map (Tuple.mapBoth Time.posixToMillis Time.posixToMillis)

                            txsFilterA2b =
                                AssocList.get (TxsFilterAggEdge True rid) model.txsFilters

                            txsFilterB2a =
                                AssocList.get (TxsFilterAggEdge False rid) model.txsFilters
                        in
                        Maybe.map2
                            (\ar1 ar2 ->
                                ( Time.millisToPosix (min (Tuple.first ar1) (Tuple.first ar2))
                                , Time.millisToPosix (max (Tuple.second ar1) (Tuple.second ar2))
                                )
                                    |> RelationDetails.init uc txsFilterA2b txsFilterB2a aggEdge
                                    |> RelationDetails rid
                            )
                            maybeAr1
                            maybeAr2
                    )
    in
    (case ( model.selection, model.details ) of
        ( SelectedAddress id, Just (AddressDetails aid _) ) ->
            if id == aid then
                model.details

            else
                makeAddressDetails id

        ( SelectedConversionEdge id, Just (ConversionDetails cid _) ) ->
            if id == cid then
                model.details

            else
                Dict.get id model.network.conversions
                    |> Maybe.map (ConversionDetails.init >> ConversionDetails id)

        ( SelectedConversionEdge id, _ ) ->
            Dict.get id model.network.conversions
                |> Maybe.map (ConversionDetails.init >> ConversionDetails id)

        ( SelectedAddress id, _ ) ->
            makeAddressDetails id

        ( SelectedTx id, Just (TxDetails tid _) ) ->
            if id == tid then
                model.details

            else
                makeTxDetails id

        ( SelectedTx id, _ ) ->
            makeTxDetails id

        ( SelectedAggEdge id, Just (RelationDetails tid d) ) ->
            if id == tid then
                let
                    stillLoading =
                        (RemoteData.isSuccess d.aggEdge.a2b |> not) || (RemoteData.isSuccess d.aggEdge.b2a |> not)
                in
                if stillLoading then
                    case Dict.get tid model.network.aggEdges of
                        Just aggEdge ->
                            -- make sure the aggEdge is up to date, to avoid stale data in RelationDetails view
                            -- needed for asset selection
                            d
                                |> RelationDetails.updateAggEdge uc aggEdge
                                |> RelationDetails tid
                                |> Just

                        Nothing ->
                            model.details

                else
                    model.details

            else
                makeRelationDetails id

        ( SelectedAggEdge id, _ ) ->
            makeRelationDetails id

        ( MultiSelect _, _ ) ->
            Nothing

        ( WillSelectTx _, _ ) ->
            model.details

        ( WillSelectAddress _, _ ) ->
            model.details

        ( WillSelectAggEdge _, _ ) ->
            model.details

        ( NoSelection, _ ) ->
            Nothing
    )
        |> Maybe.map
            (\details ->
                (case details of
                    ConversionDetails _ _ ->
                        n (Just details)

                    RelationDetails rid rd ->
                        Dict.get rid model.network.aggEdges
                            |> Maybe.map (flip s_aggEdge rd >> RelationDetails rid >> Just)
                            |> Maybe.withDefault Nothing
                            |> n

                    TxDetails tid td ->
                        Dict.get tid model.network.txs
                            |> Maybe.map
                                (flip s_tx td
                                    >> TxDetails.loadTxDetailsDataAccount
                                    >> mapFirst (TxDetails tid >> Just)
                                )
                            |> Maybe.withDefault (n Nothing)

                    AddressDetails aid ad ->
                        let
                            dateFilterPreset =
                                case model.route of
                                    Route.Network _ (Route.Address _ dateFilter) ->
                                        dateFilter

                                    _ ->
                                        Nothing

                            aidOld =
                                case model.details of
                                    Just (AddressDetails a _) ->
                                        Just a

                                    _ ->
                                        Nothing

                            refreshAddressData =
                                if aidOld /= Just aid then
                                    BrowserGotAddressDataToRefresh
                                        |> Api.GetAddressEffect
                                            { currency = Id.network aid
                                            , address = Id.id aid
                                            , includeActors = True
                                            }
                                        |> ApiEffect
                                        |> List.singleton

                                else
                                    []
                        in
                        Dict.get aid model.network.addresses
                            |> Maybe.map
                                (AddressDetails.syncByAddress uc model.network model.clusters dateFilterPreset ad
                                    >> mapFirst (AddressDetails aid >> Just)
                                    >> mapSecond ((++) refreshAddressData)
                                )
                            |> Maybe.withDefault (n Nothing)
                )
                    |> mapFirst (flip s_details model)
            )
        |> Maybe.withDefault (n { model | details = Nothing })


resultLineToRoute : Search.ResultLine -> Route
resultLineToRoute search =
    case search of
        Search.Address net address ->
            Route.Network net (Route.Address address Nothing)

        Search.Tx net h ->
            Route.Network net (Route.Tx h)

        Search.Block net b ->
            Route.Network net (Route.Block b)

        Search.Label s ->
            Route.Label s

        Search.Actor ( id, _ ) ->
            Route.Actor id

        Search.Custom _ ->
            Route.Root


{-| The graph-node id a search result refers to, if any. Only addresses and
txs are nodes on the graph; blocks/labels/actors have no node to pan to.
-}
resultLineToId : Search.ResultLine -> Maybe Id
resultLineToId search =
    case search of
        Search.Address net address ->
            Just (Id.init net address)

        Search.Tx net h ->
            Just (Id.init net h)

        _ ->
            Nothing


updateByMsg : Update.Config -> Msg -> Model -> ( Model, List Effect )
updateByMsg uc msg model =
    case Log.truncate "msg" msg of
        ConversionDetailsMsg _ (ConversionDetails.UserClickedTxCheckboxInTable txId) ->
            addOrRemoveTx Nothing txId model
                |> and (setTracingMode TransactionTracingMode)

        ConversionDetailsMsg _ smsg ->
            case model.details of
                Just (ConversionDetails cid cModel) ->
                    let
                        ( nm, eff ) =
                            ConversionDetails.update smsg cModel
                    in
                    ( { model | details = Just (ConversionDetails cid nm) }
                    , eff
                    )

                _ ->
                    n model

        EventualMessagesHeartBeat ->
            let
                ( nm, cmd ) =
                    EventualMessages.heartBeat model.eventualMessages
            in
            ( { model | eventualMessages = nm }, cmd |> Maybe.map (CmdEffect >> List.singleton) |> Maybe.withDefault [] )

        UserOpensDialogWindow windowType ->
            case windowType of
                TagsList id ->
                    let
                        addressTagsEffect =
                            UserGotDataForTagsListDialog id
                                |> Api.GetAddressTagsEffect
                                    { currency = Id.network id
                                    , address = Id.id id
                                    , pagesize = TagsTable.pagesize
                                    , nextpage = Nothing
                                    , includeBestClusterTag = True
                                    }
                                |> ApiEffect
                    in
                    ( model
                    , [ addressTagsEffect ]
                    )

                AddTags _ ->
                    -- The dialog is the shell's; see OpenAddTagDialog.
                    n model

        UserGotDataForTagsListDialog _ _ ->
            -- Pathfinder keeps no state for this; the shell does the work,
            -- via appLevelOutMsgs.
            n model

        UserGotMoreAddressTagsForDialog _ _ ->
            -- Pathfinder keeps no state for this; the shell does the work,
            -- via appLevelOutMsgs.
            n model

        UserGotClusterTagsForDialog _ _ ->
            -- Pathfinder keeps no state for this; the shell does the work,
            -- via appLevelOutMsgs.
            n model

        UserGotMoreClusterTagsForDialog _ _ ->
            -- Pathfinder keeps no state for this; the shell does the work,
            -- via appLevelOutMsgs.
            n model

        RuntimePostponedUpdateByRoute route ->
            updateByRoute uc route model

        PluginMsg _ ->
            -- Pathfinder keeps no state for this; the shell does the work,
            -- via appLevelOutMsgs.
            n model

        UserClickedExportGraph _ ->
            n model

        BrowserGotTagSummariesForExportGraphTxsAsCSV area onlyVisibleIos includesBestClusterTag tagSummaries ->
            let
                -- Add received tag summaries to model
                ( modelWithTags, _ ) =
                    tagSummaries
                        |> List.foldl
                            (\( id, ts ) ->
                                addTagSummaryToModel includesBestClusterTag id ts
                                    |> and
                            )
                            (n model)

                allAddresses =
                    Dict.values modelWithTags.network.txs
                        |> getToAndFromAddresses uc onlyVisibleIos

                -- Check if all addresses now have their tag summaries loaded
                stillMissing =
                    allAddresses
                        |> List.filter
                            (\( network, addr ) ->
                                Id.init network addr
                                    |> isTagSummaryLoaded True modelWithTags.tagSummaries
                                    |> not
                            )
            in
            -- Only generate export when ALL tag summaries are loaded
            if List.isEmpty stillMissing then
                generateGraphTxsExport uc area onlyVisibleIos modelWithTags

            else
                -- Still waiting for more tag summaries, just update the model
                n modelWithTags

        UserClickedSaveGraph time ->
            ( model
            , [ (case time of
                    Nothing ->
                        Time.now
                            |> Task.perform (Just >> UserClickedSaveGraph)

                    Just t ->
                        Pathfinder.encode model
                            |> pair
                                (makeGraphFilename uc.locale t model.name ++ ".gs")
                            |> Ports.serialize
                )
                    |> Pathfinder.CmdEffect
              ]
            )
                |> and setClean

        NoOp ->
            n model

        UserPressedSearchHotkey ->
            let
                newSearch =
                    OnGraphSearchUpdate.open (searchContext model) model.onGraphSearch

                focusCmd =
                    Dom.focus OnGraphSearch.inputId
                        |> Task.attempt (\_ -> NoOp)
                        |> CmdEffect
            in
            ( { model | onGraphSearch = newSearch }
            , [ focusCmd ]
            )
                |> and (panToCurrentMatch uc Nothing)

        OverviewMsg ovMsg ->
            let
                overview =
                    model.overview

                centerOn p =
                    let
                        current =
                            Transform.getCurrent model.transform
                    in
                    Transform.move { current | x = p.x, y = p.y } model.transform
            in
            case ovMsg of
                OverviewMsg.UserPressedOverview p ->
                    n { model | overview = { overview | dragging = True }, transform = centerOn p }

                OverviewMsg.UserDraggedOverview p ->
                    if overview.dragging then
                        n { model | transform = centerOn p }

                    else
                        n model

                OverviewMsg.UserReleasedOverview ->
                    n { model | overview = { overview | dragging = False } }

                OverviewMsg.UserClickedHideOverview ->
                    n { model | overview = { overview | visibility = Overview.Hidden, dragging = False } }

                OverviewMsg.UserClickedShowOverview ->
                    n { model | overview = { overview | visibility = Overview.Shown } }

        GraphFilterMsg gfMsg ->
            let
                updated =
                    { model | graphFilter = GraphFilterUpdate.update uc.locale.zone gfMsg model.graphFilter }

                filterOpen =
                    Maybe.map Tuple.first model.toolbarHovercard == Just Filter
            in
            case gfMsg of
                GraphFilterMsg.UserClickedToggleFilter ->
                    if filterOpen then
                        n { updated | toolbarHovercard = Nothing }

                    else
                        openToolbarHovercard Filter updated

                GraphFilterMsg.UserClickedCloseFilter ->
                    if filterOpen then
                        n { updated | toolbarHovercard = Nothing }

                    else
                        n updated

                _ ->
                    n updated

        OnGraphSearchMsg sbMsg ->
            let
                previousMatch =
                    OnGraphSearch.currentMatch model.onGraphSearch

                newSearch =
                    OnGraphSearchUpdate.update sbMsg (searchContext model) model.onGraphSearch

                shouldKeepFocus =
                    case sbMsg of
                        OnGraphSearchMsg.UserClickedClose ->
                            False

                        _ ->
                            True

                forcePan =
                    case sbMsg of
                        OnGraphSearchMsg.UserClickedNext ->
                            True

                        OnGraphSearchMsg.UserClickedPrev ->
                            True

                        OnGraphSearchMsg.UserPressedEnterInBox ->
                            True

                        _ ->
                            False

                prevForPan =
                    if forcePan then
                        Nothing

                    else
                        previousMatch

                focusEff =
                    if shouldKeepFocus then
                        [ Dom.focus OnGraphSearch.inputId
                            |> Task.attempt (\_ -> NoOp)
                            |> CmdEffect
                        ]

                    else
                        []
            in
            ( { model | onGraphSearch = newSearch }, focusEff )
                |> and (panToCurrentMatch uc prevForPan)

        UserClickedActor actorId ->
            -- a loaded actor opens at once (appLevelOutMsgs); any other is
            -- fetched first
            if Dict.member actorId model.actors then
                n model

            else
                ( model, [ fetchActorForDialog actorId ] )

        BrowserGotActorForDialog actorId data ->
            updateByMsg uc (BrowserGotActor actorId data) model

        BrowserGotActor id data ->
            let
                isMatchingActor ( aid, a ) =
                    let
                        isMatching ts =
                            if ts.bestActor |> Maybe.map ((==) id) |> Maybe.withDefault False then
                                Just aid

                            else
                                Nothing
                    in
                    a |> getTagsummary |> Maybe.andThen isMatching

                idsToUpdate =
                    model.tagSummaries
                        |> Dict.toList
                        |> List.filterMap isMatchingActor
            in
            n
                (idsToUpdate
                    |> List.foldl (\addressId m -> updateTagDataOnAddress addressId m)
                        { model
                            | actors = Dict.insert id data model.actors
                        }
                )

        UserPressedModKey ->
            if model.modPressed then
                -- keydown auto-repeats while the key is held
                n model

            else
                let
                    pressCount =
                        model.modKeyPressCount + 1
                in
                ( { model | modPressed = True, modKeyPressCount = pressCount, showModSelecting = False }
                , [ Process.sleep Shortcuts.hintDelayMs
                        |> Task.perform (\_ -> RuntimeModKeyHeld pressCount)
                        |> CmdEffect
                  , Process.sleep Shortcuts.modSelectingDelayMs
                        |> Task.perform (\_ -> RuntimeModKeyHeldBriefly pressCount)
                        |> CmdEffect
                  ]
                )

        RuntimeModKeyHeld pressCount ->
            -- The count ties the timer to the press that started it, so a
            -- release and re-press inside the delay does not show the hints
            -- for the old press.
            n { model | showShortcutHints = model.modPressed && pressCount == model.modKeyPressCount }

        RuntimeModKeyHeldBriefly pressCount ->
            n { model | showModSelecting = model.modPressed && pressCount == model.modKeyPressCount }

        UserReleasedModKey ->
            n { model | modPressed = False, showShortcutHints = False, showModSelecting = False }

        UserPressedShiftKey ->
            n { model | shiftPressed = True }

        UserReleasedShiftKey ->
            n { model | shiftPressed = False }

        UserReleasedEscape ->
            if model.toolbarHovercard /= Nothing then
                -- an open toolbar popover (filters, settings) closes first
                n
                    { model
                        | toolbarHovercard = Nothing
                        , graphFilter = GraphFilterUpdate.update uc.locale.zone GraphFilterMsg.UserClickedCloseFilter model.graphFilter
                    }

            else if model.onGraphSearch.visible then
                n { model | onGraphSearch = OnGraphSearchUpdate.close }

            else if model.focus /= Nothing then
                -- Escape leaves focus first, the selection stays
                n { model | focus = Nothing }

            else
                unselect model |> Tuple.mapFirst (s_details Nothing)

        UserPressedFocusKey ->
            n (toggleFocus model)

        UserClickedFocus ->
            n (startFocus { model | contextMenu = Nothing })

        UserClickedToolbarFocus ->
            -- like F: on for the selection, off again on the same selection
            n (toggleFocus model)

        UserClickedExitFocus ->
            n { model | focus = Nothing }

        UserClickedClearAll ->
            -- the one "Clear all" of the status row: leaves focus and
            -- resets the filters
            n
                { model
                    | focus = Nothing
                    , graphFilter = GraphFilterUpdate.update uc.locale.zone GraphFilterMsg.UserClickedReset model.graphFilter
                }

        UserToggledFocusAfterArrival ->
            n { model | focus = model.focus |> Maybe.map (\f -> { f | afterArrival = not f.afterArrival }) }

        UserReleasedDeleteKey ->
            deleteSelection model

        UserPressedHotkey key ->
            case key of
                "a" ->
                    let
                        -- what the filters hide (greyed in grey mode) is
                        -- not selectable, as `dropHiddenFromSelection` keeps
                        -- it out of any selection
                        hidden =
                            model.highlighting.filter

                        allAddresses =
                            Dict.keys model.network.addresses
                                |> List.filter (\a -> not (Set.member a hidden.hiddenAddresses))
                                |> List.map MSelectedAddress

                        allTxs =
                            Dict.keys model.network.txs
                                |> List.filter (\t -> not (Set.member t hidden.hiddenTxs))
                                |> List.map MSelectedTx

                        allItems =
                            allAddresses ++ allTxs
                    in
                    n (multiSelect model allItems False)

                "z" ->
                    ( model
                    , [ InternalEffect UserClickedUndo ]
                    )

                "y" ->
                    ( model
                    , [ InternalEffect UserClickedRedo ]
                    )

                "f" ->
                    ( model
                    , [ InternalEffect UserPressedSearchHotkey ]
                    )

                "d" ->
                    -- the whole graph, positions and notes included, as a
                    -- .gs handed over to a new tab; nothing to duplicate on
                    -- an empty graph
                    if Network.isEmpty model.network then
                        n model

                    else
                        ( model
                        , [ Pathfinder.encode model
                                |> Ports.openGraphInNewTab
                                |> CmdEffect
                          ]
                        )

                "k" ->
                    -- the address search box, to add more nodes
                    ( model
                    , [ Dom.focus Search.searchInputId
                            |> Task.attempt (\_ -> NoOp)
                            |> CmdEffect
                      ]
                    )

                "s" ->
                    ( model
                    , [ InternalEffect (UserClickedSaveGraph Nothing) ]
                    )

                "e" ->
                    ( model
                    , [ InternalEffect (UserClickedExportGraph Nothing) ]
                    )

                _ ->
                    n model

        BrowserGotAddressDataToRefresh data ->
            let
                id =
                    Id.init data.currency data.address
            in
            model.network
                |> Network.updateAddress id (s_data (Success data))
                |> flip s_network model
                |> updateAddressDetails id
                    (\ad ->
                        n
                            { ad
                                | address = s_data (Success data) ad.address
                            }
                    )

        BrowserGotAddressData { id, pos, autoLinkTxInTraceMode } data ->
            let
                condFetchEgonet =
                    fetchEgonet id autoLinkTxInTraceMode data
            in
            if pos == Auto && not (Network.isEmpty model.network) && Network.findAddressCoords id model.network == Nothing then
                let
                    ( newModel, eff ) =
                        condFetchEgonet model
                in
                if List.isEmpty eff then
                    browserGotAddressData uc id Auto data newModel
                        |> and condFetchEgonet

                else
                    ( newModel, eff )

            else
                browserGotAddressData uc id pos data model
                    |> and condFetchEgonet

        BrowserGotAddressPubkeyRelations id x ->
            let
                modelWithRelations =
                    updateAddressRelatedData id x model

                nextFetch =
                    x.nextPage
                        |> Maybe.map (\nextPage -> fetchAddressPubkeyRelations id (Just nextPage))
                        |> Maybe.Extra.toList
            in
            ( modelWithRelations, nextFetch )

        BrowserGotRelationsToVisibleNeighbors { id, dir, requestIds, autoLinkInTraceMode } { neighbors } ->
            let
                neighborIds =
                    neighbors
                        |> List.map (\{ address } -> Id.init address.currency address.address)

                nset =
                    Set.fromList neighborIds

                upd nid edge =
                    if edge.a == nid && dir == Outgoing then
                        { edge
                            | b2a =
                                if RemoteData.isSuccess edge.b2a then
                                    edge.b2a

                                else
                                    Success Nothing
                        }

                    else if edge.a == nid && dir == Incoming then
                        { edge
                            | a2b =
                                if RemoteData.isSuccess edge.a2b then
                                    edge.a2b

                                else
                                    Success Nothing
                        }

                    else if edge.b == nid && dir == Outgoing then
                        { edge
                            | a2b =
                                if RemoteData.isSuccess edge.a2b then
                                    edge.a2b

                                else
                                    Success Nothing
                        }

                    else if edge.b == nid && dir == Incoming then
                        { edge
                            | b2a =
                                if RemoteData.isSuccess edge.b2a then
                                    edge.b2a

                                else
                                    Success Nothing
                        }

                    else
                        edge

                newModel =
                    neighbors
                        |> List.foldl
                            (\neighbor mo ->
                                mo.network
                                    |> Network.upsertAggEdgeData model.config id dir neighbor
                                    |> flip s_network mo
                            )
                            (CheckingNeighbors.insert dir id neighbors model.checkingNeighbors
                                |> flip s_checkingNeighbors model
                            )

                isEmpty =
                    -- both directions have been checked and there are no neighbors
                    CheckingNeighbors.isEmpty id newModel.checkingNeighbors

                newModel2 =
                    requestIds
                        |> List.filter (flip Set.member nset >> not)
                        |> List.foldl
                            (\nid ->
                                upd nid
                                    |> Network.rupsertAggEdge model.config (AggEdge.initId id nid)
                            )
                            newModel.network
                        |> flip s_network newModel
            in
            if newModel2.config.tracingMode == AggregateTracingMode && not isEmpty then
                CheckingNeighbors.getData id newModel2.checkingNeighbors
                    |> Maybe.map2
                        (\nid data ->
                            newModel2.checkingNeighbors
                                |> CheckingNeighbors.removeAll id
                                |> flip s_checkingNeighbors newModel2
                                |> browserGotAddressData uc id (NextTo ( Direction.flip dir, nid )) data
                        )
                        (List.head neighborIds)
                    |> Maybe.withDefault (n newModel2)

            else if isEmpty then
                CheckingNeighbors.getData id model.checkingNeighbors
                    -- in newModel2 it's already empty
                    |> Maybe.map
                        (\data ->
                            browserGotAddressData uc id Auto data newModel2
                        )
                    |> Maybe.withDefault (n newModel2)

            else
                neighbors
                    |> List.concatMap
                        (\nbr ->
                            let
                                isToLargeToLoadLinks a b =
                                    let
                                        maxTxs =
                                            10000

                                        noTx adr =
                                            adr.noIncomingTxs + adr.noOutgoingTxs
                                    in
                                    noTx a > maxTxs && noTx b > maxTxs

                                addressId =
                                    Id.init nbr.address.currency nbr.address.address

                                nbrData =
                                    nbr.address

                                aData =
                                    CheckingNeighbors.getData id model.checkingNeighbors

                                loadBetweenLinks =
                                    aData
                                        |> Maybe.map (flip isToLargeToLoadLinks nbrData >> not)
                                        |> Maybe.withDefault False

                                txs =
                                    Dict.get (AggEdge.initId id addressId) newModel2.network.aggEdges
                                        |> Maybe.map .txs
                                        |> Maybe.withDefault Set.empty

                                -- Skip auto-linking when either endpoint is a smart
                                -- contract: contract calls add noise to traces.
                                -- Override with Config.Pathfinder.autoLinkContractAddresses.
                                isContractInvolved =
                                    (nbrData.isContract == Just True)
                                        || (aData
                                                |> Maybe.andThen .isContract
                                                |> Maybe.withDefault False
                                           )

                                autoLink =
                                    autoLinkInTraceMode
                                        && (autoLinkContractAddresses || not isContractInvolved)
                            in
                            if model.config.tracingMode == TransactionTracingMode && Set.isEmpty txs then
                                getNextTxEffects newModel2.network
                                    addressId
                                    (Direction.flip dir)
                                    { addBetweenLinks = autoLink && loadBetweenLinks, addAnyLinks = autoLink }
                                    (Just id)

                            else
                                []
                        )
                    |> pair newModel2

        BrowserGotClusterData clusterId data ->
            let
                setServiceType addr =
                    Just data
                        |> getAddressType addr
                        |> flip s_addressServiceType addr
            in
            n
                { model
                    | clusters = Dict.insert clusterId (Success data) model.clusters
                    , network =
                        Network.updateAddressesByClusterId clusterId setServiceType model.network
                }

        SearchMsg m ->
            case m of
                Search.BrowserGotMultiSearchResult term result ->
                    let
                        -- Compute viewport center in graph coordinates for placing new nodes
                        viewportCenter =
                            Transform.getCurrent model.transform
                                |> (\t -> AtViewportCenter (t.x / unit) (t.y / unit))

                        addAccAddr aId ( x, eff ) =
                            loadAddressWithPosition True viewportCenter aId x |> Tuple.mapSecond ((++) eff)

                        addAccTxs aId ( x, eff ) =
                            loadTxWithPosition viewportCenter True True aId x |> Tuple.mapSecond ((++) eff)

                        addressesToAdd =
                            result.currencies
                                |> List.concatMap
                                    (\c ->
                                        c.addresses
                                            |> List.map (Tuple.pair c.currency)
                                    )
                                |> List.map (\( currency, addr ) -> Id.init currency addr)

                        txsToAdd =
                            result.currencies
                                |> List.concatMap
                                    (\c ->
                                        c.txs
                                            |> List.map (Tuple.pair c.currency)
                                    )
                                |> List.map (\( currency, txh ) -> Id.init currency txh)

                        modelWithTxsAdded =
                            txsToAdd |> List.foldl addAccTxs ( model, [] )

                        found =
                            not (List.isEmpty addressesToAdd && List.isEmpty txsToAdd)
                    in
                    if found then
                        addressesToAdd
                            |> List.foldl addAccAddr modelWithTxsAdded
                            |> and (setDirty True)
                            |> and (settleMultiAddTerm term MultiAddAdded)

                    else
                        settleMultiAddTerm term MultiAddNotFound model

                Search.BrowserGotMultiSearchError term ->
                    settleMultiAddTerm term MultiAddFailed model

                Search.UserClicksResultLine ->
                    let
                        query =
                            Search.query model.search

                        selectedValue =
                            Search.selectedValue model.search

                        ( search, eff ) =
                            Search.update m model.search

                        m2 =
                            { model | search = search }
                    in
                    if String.isEmpty query then
                        n m2

                    else
                        case selectedValue of
                            Just value ->
                                -- Pan to the node only on an explicit search.
                                -- panToId is a no-op unless the node is
                                -- already on the graph (matchCoords).
                                let
                                    ( m3, panEff ) =
                                        resultLineToId value
                                            |> Maybe.map (\id -> panToId uc id m2)
                                            |> Maybe.withDefault (n m2)
                                in
                                value
                                    |> resultLineToRoute
                                    |> NavPushRouteEffect
                                    |> flip (::)
                                        (List.map Pathfinder.SearchEffect eff ++ panEff)
                                    |> Tuple.pair m3

                            Nothing ->
                                ( m2, List.map Pathfinder.SearchEffect eff )
                                    |> and (multiSearch query)

                Search.UserClicksRecentResultLine rl ->
                    let
                        ( search, eff ) =
                            Search.update m model.search

                        m2 =
                            { model | search = search }

                        ( m3, panEff ) =
                            resultLineToId rl
                                |> Maybe.map (\id -> panToId uc id m2)
                                |> Maybe.withDefault (n m2)
                    in
                    rl
                        |> resultLineToRoute
                        |> NavPushRouteEffect
                        |> flip (::) (List.map Pathfinder.SearchEffect eff ++ panEff)
                        |> Tuple.pair m3

                _ ->
                    Search.update m model.search
                        |> Tuple.mapFirst (\s -> s_search s model)
                        |> Tuple.mapSecond (List.map Pathfinder.SearchEffect)

        UserToggledSelectionList list ->
            n
                { model
                    | openSelectionLists =
                        if List.member list model.openSelectionLists then
                            List.filter ((/=) list) model.openSelectionLists

                        else
                            list :: model.openSelectionLists
                }

        UserSortedSelectedTxs state ->
            n { model | selectedTxsSort = Just state }

        UserClosedDetailsView ->
            -- unmark the selected nodes too: resetting only `selection` left
            -- them drawn as selected, stuck (multi-selection toolbar's clear)
            unselect model

        TxDetailsMsg (TxDetails.UserClickedTxInSubTxsTable tx) ->
            addOrRemoveTx (Just (Id.init tx.network tx.fromAddress)) (Id.init tx.network tx.identifier) model
                |> and (setTracingMode TransactionTracingMode)

        TxDetailsMsg submsg ->
            case model.details of
                Just (TxDetails id txViewState) ->
                    let
                        ( nVs, eff ) =
                            TxDetails.update submsg txViewState
                    in
                    ( { model | details = Just (TxDetails id nVs) }, eff )

                _ ->
                    n model

        RelationDetailsMsg id submsg ->
            (case submsg of
                RelationDetails.UserClickedTxCheckboxInTable tx ->
                    addOrRemoveTx Nothing (Tx.getTxIdForRelationTx tx) model
                        |> and (setTracingMode TransactionTracingMode)

                RelationDetails.UserClickedTx txId ->
                    userClickedTx uc txId model
                        |> and (setTracingMode TransactionTracingMode)

                RelationDetails.UserClickedAllTxCheckboxInTable isA2b ->
                    getRelationDetails model id
                        |> Maybe.map
                            (\rdModel ->
                                let
                                    gs =
                                        RelationDetails.gettersAndSetters isA2b
                                in
                                gs.getTable rdModel
                                    |> .table
                                    |> InfiniteTable.getPage
                                    |> List.map Tx.getTxIdForRelationTx
                                    |> flip (checkAllTxs uc Nothing) model
                                    |> and (setTracingMode TransactionTracingMode)
                            )
                        |> Maybe.withDefault (n model)

                RelationDetails.ExportCSVMsg isA2b tbl ms ->
                    let
                        config =
                            RelationDetails.makeExportCSVConfig uc isA2b id tbl

                        ( exportCSV, eff ) =
                            ExportCSV.update ms config model.exportCSV
                    in
                    ( { model | exportCSV = exportCSV }
                    , eff
                    )

                RelationDetails.BrowserGotLinksForExport isA2b tbl data ->
                    let
                        config =
                            RelationDetails.makeExportCSVConfig uc isA2b id tbl

                        ( exportCSV, eff ) =
                            ExportCSV.gotData uc config ( data.links, data.nextPage ) model.exportCSV
                    in
                    ( { model | exportCSV = exportCSV }
                    , eff
                    )

                RelationDetails.TooltipMsg tm ->
                    handleTooltipMsg tm model

                _ ->
                    n model
            )
                |> and (updateRelationDetails uc id submsg)

        AddressDetailsMsg _ (AddressDetails.UserClickedActor actorId) ->
            updateByMsg uc (UserClickedActor actorId) model

        AddressDetailsMsg addressId subm ->
            let
                network =
                    Id.network addressId

                fetchTagSummariesForNeigbors neighbors =
                    neighbors
                        |> List.map (.address >> .address)
                        |> fetchTagSummaryForIds True model BrowserGotTagSummaries network
                        |> pair model
                        |> and
                            (AddressDetails.update uc subm
                                |> updateAddressDetails addressId
                            )
            in
            case subm of
                AddressDetails.GotNeighborsForAddressDetails _ _ { neighbors } ->
                    fetchTagSummariesForNeigbors neighbors

                AddressDetails.BrowserGotAddressesForTags _ addresses ->
                    addresses
                        |> List.map .address
                        |> fetchTagSummaryForIds False model BrowserGotTagSummaries network
                        |> pair model
                        |> and
                            (AddressDetails.update uc subm
                                |> updateAddressDetails addressId
                            )

                AddressDetails.BrowserGotPubkeyRelations x ->
                    updateAddressRelatedData addressId x model
                        |> updateAddressDetails addressId
                            (AddressDetails.update uc subm)

                AddressDetails.UserClickedAddressCheckboxInTable id ->
                    -- related (cluster/pubkey) addresses go below the selected one
                    userClickedAddressCheckboxInTable (Below addressId) id model

                AddressDetails.UserClickedAggEdgeCheckboxInTable dir anchorId data ->
                    userClickedAggEdgeCheckboxInTable dir anchorId data model

                AddressDetails.UserClickedAllTxCheckboxInTable ->
                    case model.details of
                        Just (AddressDetails _ data) ->
                            data.txs
                                |> RemoteData.map
                                    (.table
                                        >> InfiniteTable.getPage
                                        >> List.map Tx.getTxIdForAddressTx
                                        >> flip (checkAllTxs uc (Just addressId)) model
                                    )
                                |> RemoteData.withDefault (n model)

                        _ ->
                            n model

                AddressDetails.UserClickedTxCheckboxInTable tx ->
                    addOrRemoveTx (Just addressId) (Tx.getTxIdForAddressTx tx) model

                AddressDetails.UserClickedTx id ->
                    userClickedTx uc id model

                AddressDetails.TooltipMsg tm ->
                    handleTooltipMsg tm model

                AddressDetails.ExportCSVMsg table ms ->
                    let
                        config =
                            AddressDetails.makeExportCSVConfig uc addressId table

                        ( exportCSV, eff ) =
                            ExportCSV.update ms config model.exportCSV
                    in
                    ( { model | exportCSV = exportCSV }
                    , eff
                    )

                AddressDetails.GotAddressTxsForExport table data ->
                    let
                        nw =
                            Id.network addressId
                    in
                    if nw |> Data.isAccountLike then
                        let
                            addressTxs =
                                data.addressTxs
                                    |> List.filterMap
                                        (\tx ->
                                            case tx of
                                                Api.Data.AddressTxAddressTxUtxo _ ->
                                                    Nothing

                                                Api.Data.AddressTxTxAccount t ->
                                                    Just t
                                        )
                        in
                        getTagsForExport addressId table ( addressTxs, data.nextPage ) model

                    else
                        let
                            addressTxs =
                                data.addressTxs
                                    |> List.filterMap
                                        (\tx ->
                                            case tx of
                                                Api.Data.AddressTxAddressTxUtxo t ->
                                                    Just t

                                                Api.Data.AddressTxTxAccount _ ->
                                                    Nothing
                                        )
                        in
                        ( model
                        , AddressDetails.BrowserGotBulkTxsForExport table addressTxs data.nextPage 0 []
                            >> AddressDetailsMsg addressId
                            |> BulkGetTxEffect
                                { currency = nw
                                , txs =
                                    List.map .txHash addressTxs
                                        |> List.take bulkFetchSizeForExportSize
                                }
                            |> ApiEffect
                            |> List.singleton
                        )

                AddressDetails.BrowserGotBulkTxsForExport table addressTxs nextPage fetchedIOprev fetched txs ->
                    let
                        all =
                            fetched ++ txs

                        fetchedSize =
                            List.length all

                        addressTxsDict =
                            addressTxs
                                |> List.map (\t -> ( t.txHash, t ))
                                |> Dict.fromList

                        fetchedIO =
                            txs
                                |> List.foldl
                                    (\( txHash, tx ) sum ->
                                        case tx of
                                            Api.Data.TxTxUtxo t ->
                                                Dict.get txHash addressTxsDict
                                                    |> Maybe.andThen
                                                        (\atx ->
                                                            if atx.value.value > 0 then
                                                                t.inputs

                                                            else
                                                                t.outputs
                                                        )
                                                    |> Maybe.map
                                                        (List.filterMap
                                                            (.address >> List.head)
                                                            >> Set.fromList
                                                        )
                                                    |> Maybe.map Set.size
                                                    |> Maybe.withDefault 0
                                                    |> (+) sum

                                            Api.Data.TxTxAccount _ ->
                                                sum
                                    )
                                    0
                                |> (+) fetchedIOprev

                        config =
                            AddressDetails.makeExportCSVConfig uc addressId table

                        nextTxs =
                            List.map .txHash addressTxs
                                |> List.drop fetchedSize
                                |> List.take bulkFetchSizeForExportSize
                    in
                    if fetchedIO >= ExportCSV.getNumberOfRows config || List.isEmpty nextTxs then
                        let
                            merged =
                                all
                                    |> mergeAddressTxsAndTxs uc (Id.id addressId) addressTxs
                        in
                        getTagsForExport addressId table ( merged, nextPage ) model

                    else
                        ( model
                        , AddressDetails.BrowserGotBulkTxsForExport table addressTxs nextPage fetchedIO all
                            >> AddressDetailsMsg addressId
                            |> BulkGetTxEffect
                                { currency = Id.network addressId
                                , txs = nextTxs
                                }
                            |> ApiEffect
                            |> List.singleton
                        )

                AddressDetails.BrowserGotBulkTagsForExport table data includesBestClusterTag tagSummeries ->
                    let
                        -- throw away the fetch actor effects
                        ( modelWithTags, _ ) =
                            tagSummeries
                                |> List.foldl
                                    (\( id, ts ) ->
                                        addTagSummaryToModel includesBestClusterTag id ts
                                            |> and
                                    )
                                    (n model)

                        dataWithTags =
                            data
                                |> mapFirst (addFeeRows uc addressId)
                                |> mapFirst
                                    (List.map
                                        (\tx ->
                                            ( tx
                                            , Id.init tx.currency tx.fromAddress
                                                |> getHavingTags modelWithTags
                                                |> getTagsummary
                                            , Id.init tx.currency tx.toAddress
                                                |> getHavingTags modelWithTags
                                                |> getTagsummary
                                            )
                                        )
                                    )

                        config =
                            AddressDetails.makeExportCSVConfig uc addressId table

                        ( exportCSV, eff ) =
                            ExportCSV.gotData uc config dataWithTags model.exportCSV
                    in
                    ( { model | exportCSV = exportCSV }
                    , eff
                    )

                _ ->
                    model
                        |> updateAddressDetails addressId
                            (AddressDetails.update uc subm)

        UserClickedRestart ->
            -- Nothing to do here: the reset itself is the shell's, via
            -- ConfirmRestart / Restart from appLevelOutMsgs.
            n model

        UserClickedRestartYes ->
            -- See UserClickedRestart.
            n model

        UserClickedUndo ->
            undoRedo History.undo model

        UserClickedRedo ->
            undoRedo History.redo model

        UserClickedGraph dragging ->
            let
                click =
                    case dragging of
                        NoDragging ->
                            True

                        Dragging _ start current ->
                            draggingToClick start current

                        DraggingNode _ start current ->
                            draggingToClick start current

                m1 =
                    model
                        |> s_toolbarHovercard Nothing
                        |> s_contextMenu Nothing
            in
            if click && not (addsToSelection model) then
                unselect m1

            else
                n m1

        UserClickedFitGraph ->
            fitGraph uc model
                |> n

        BrowserWaitedAfterReleasingMouseButton ->
            case model.dragging of
                NoDragging ->
                    n model

                Dragging tm start now ->
                    case model.pointerTool of
                        Select ->
                            let
                                crd =
                                    case tm.state of
                                        Transform.Settled c ->
                                            c

                                        Transform.Transitioning v ->
                                            v.from

                                z =
                                    value crd.z

                                bbox =
                                    { x =
                                        ((Basics.min start.x now.x + originShiftX) * z) + crd.x
                                    , y =
                                        (Basics.min start.y now.y * z) + crd.y
                                    , width =
                                        abs (start.x - now.x) * z
                                    , height =
                                        abs (start.y - now.y) * z
                                    }

                                isInBBoxTx =
                                    Tx.getCoords
                                        >> Maybe.map (coordsWithUnit >> isInBBox bbox)
                                        >> Maybe.withDefault False

                                isInBBoxAddr =
                                    Address.getCoords
                                        >> coordsWithUnit
                                        >> isInBBox bbox

                                selectedTxs =
                                    List.filter isInBBoxTx (Dict.values model.network.txs) |> List.map (.id >> MSelectedTx)

                                selectedAdr =
                                    List.filter isInBBoxAddr (Dict.values model.network.addresses) |> List.map (.id >> MSelectedAddress)

                                modelS =
                                    multiSelect model (selectedTxs ++ selectedAdr) (addsToSelection model)
                            in
                            n
                                { modelS
                                    | dragging = NoDragging
                                    , pointerTool = Drag
                                }

                        Drag ->
                            n model

                DraggingNode _ _ _ ->
                    n model

        UserReleasesMouseButton ->
            -- End any active mid-edge label drag in addition to the normal
            -- node/graph drag flow.
            -- Also ends a swap-icon drag.
            let
                model_ =
                    { model | draggingAggEdgeLabel = Nothing, draggingConversionNode = Nothing }
            in
            case model_.dragging of
                NoDragging ->
                    case model.draggingConversionNode of
                        Just nodeDrag ->
                            releaseConversionNode nodeDrag model_

                        Nothing ->
                            n model_

                Dragging _ _ _ ->
                    case model_.pointerTool of
                        Select ->
                            ( model_
                            , Process.sleep 0
                                |> Task.perform (\_ -> BrowserWaitedAfterReleasingMouseButton)
                                |> CmdEffect
                                |> List.singleton
                            )

                        Drag ->
                            n
                                { model_
                                    | dragging = NoDragging
                                }

                DraggingNode id _ _ ->
                    let
                        moveNode txOrAdrId net =
                            Network.updateAddress txOrAdrId Node.release net
                                |> Network.updateTx txOrAdrId
                                    Node.release

                        moveSelectedNode sel net =
                            case sel of
                                MSelectedAddress aid ->
                                    moveNode aid net

                                MSelectedTx tid ->
                                    moveNode tid net

                        network =
                            case model_.selection of
                                MultiSelect sel ->
                                    List.foldl moveSelectedNode model_.network sel

                                _ ->
                                    moveNode id model_.network

                        nn =
                            (if model_.config.snapToGrid then
                                network |> Network.snapToGrid

                             else
                                network
                            )
                                |> (if model_.config.avoidOverlapingNodes then
                                        Network.resolveOverlapsExcept Network.Compact (Set.singleton id)

                                    else
                                        identity
                                   )
                    in
                    n
                        { model_
                            | network = nn
                            , dragging = NoDragging
                        }

        UserWheeledOnGraph x y z ->
            uc.size
                |> Maybe.map
                    (\size ->
                        { model
                            | transform =
                                Transform.wheel
                                    { width = size.width
                                    , height = size.height
                                    }
                                    x
                                    y
                                    (z * zoomFactor)
                                    model.transform
                        }
                    )
                |> Maybe.withDefault model
                |> n

        UserPushesLeftMouseButtonOnGraph coords ->
            { model
                | dragging =
                    case ( model.dragging, model.transform.state ) of
                        ( NoDragging, Transform.Settled _ ) ->
                            Dragging model.transform (relativeToGraphZero uc.size coords) (relativeToGraphZero uc.size coords)

                        _ ->
                            NoDragging
            }
                |> (if not (addsToSelection model) && model.pointerTool == Select then
                        unselect

                    else
                        n
                   )

        UserPushesRightMouseButtonOnGraph coords ->
            { model
                | pointerTool = Select
                , dragging =
                    case ( model.dragging, model.transform.state ) of
                        ( NoDragging, Transform.Settled _ ) ->
                            Dragging model.transform (relativeToGraphZero uc.size coords) (relativeToGraphZero uc.size coords)

                        _ ->
                            NoDragging
            }
                |> (if not (addsToSelection model) then
                        unselect

                    else
                        n
                   )

        UserPushesLeftMouseButtonOnAddress id coords ->
            ( { model
                | dragging =
                    case ( model.dragging, model.transform.state ) of
                        ( NoDragging, Transform.Settled _ ) ->
                            DraggingNode id coords coords

                        _ ->
                            model.dragging
              }
            , []
            )

        UserMovesMouseOverTx id ->
            handleTxHover id model

        UserMovesMouseOverAddress id ->
            if model.hovered == HoveredAddress id then
                n model

            else
                let
                    showHover _ =
                        let
                            unhovered =
                                unhover model

                            nw2 =
                                unhovered.network.addresses
                                    |> Dict.get id
                                    |> Maybe.andThen Address.getClusterId
                                    |> Maybe.map (\e -> Network.updateAddressesByClusterId e (s_clusterSiblingHovered True) unhovered.network)
                                    |> Maybe.withDefault model.network
                                    -- the same address on other chains, if on the graph
                                    |> Network.setCrosschainSiblingsHovered id
                        in
                        { unhovered
                            | hovered = HoveredAddress id
                            , network = nw2
                        }
                in
                case model.details of
                    Just (AddressDetails aid _) ->
                        if id /= aid then
                            showHover () |> n

                        else
                            n model

                    _ ->
                        showHover () |> n

        UserMovesMouseOutAddress _ ->
            unhover model
                |> n

        UserMovesMouseOutTx _ ->
            unhover model |> n

        UserPushesLeftMouseButtonOnUtxoTx id coords ->
            ( { model
                | dragging =
                    case ( model.dragging, model.transform.state ) of
                        ( NoDragging, Transform.Settled _ ) ->
                            DraggingNode id coords coords

                        _ ->
                            model.dragging
              }
            , []
            )

        UserMovesMouseOnGraph coords ->
            case ( model.draggingConversionNode, model.draggingAggEdgeLabel ) of
                ( Just nodeDrag, _ ) ->
                    let
                        vector =
                            Transform.vector nodeDrag.start coords model.transform
                    in
                    ( { model
                        | network =
                            Network.updateConversionEdge nodeDrag.key
                                (\edge ->
                                    { edge
                                        | nodeOffset =
                                            Just
                                                { x = nodeDrag.baseOffset.x + vector.x
                                                , y = nodeDrag.baseOffset.y + vector.y
                                                }
                                    }
                                )
                                model.network
                      }
                    , []
                    )

                ( Nothing, Just labelDrag ) ->
                    let
                        vector =
                            Transform.vector labelDrag.start coords model.transform

                        newOffset =
                            { x = labelDrag.baseOffset.x + vector.x
                            , y = labelDrag.baseOffset.y + vector.y
                            }
                    in
                    ( { model
                        | network =
                            Network.updateAggEdge labelDrag.key
                                (\edge -> { edge | labelOffset = Just newOffset })
                                model.network
                      }
                    , []
                    )

                ( Nothing, Nothing ) ->
                    case model.dragging of
                        NoDragging ->
                            ( model, [] )

                        Dragging transform start _ ->
                            (case model.pointerTool of
                                Drag ->
                                    { model
                                        | transform = Transform.update start (relativeToGraphZero uc.size coords) transform
                                        , dragging = Dragging transform start (relativeToGraphZero uc.size coords)
                                    }

                                Select ->
                                    { model
                                        | dragging = Dragging transform start (relativeToGraphZero uc.size coords)
                                    }
                            )
                                |> n

                        DraggingNode id start _ ->
                            let
                                vector =
                                    Transform.vector start coords model.transform

                                vectorRel =
                                    { x = vector.x / unit
                                    , y = vector.y / unit
                                    }

                                moveNode txOrAdrId net =
                                    Network.updateAddress txOrAdrId (Node.move vectorRel) net
                                        |> Network.updateTx txOrAdrId
                                            (Node.move vectorRel)

                                moveSelectedNode sel net =
                                    case sel of
                                        MSelectedAddress aid ->
                                            moveNode aid net

                                        MSelectedTx tid ->
                                            moveNode tid net

                                network =
                                    case model.selection of
                                        MultiSelect sel ->
                                            List.foldl moveSelectedNode model.network sel

                                        _ ->
                                            moveNode id model.network
                            in
                            ( { model
                                | network = network
                                , dragging = DraggingNode id start coords
                              }
                            , [ RepositionTooltipEffect ]
                            )

        AnimationFrameDeltaForTransform delta ->
            ( { model
                | transform = Transform.transition delta model.transform
              }
            , [ RepositionTooltipEffect ]
            )

        AnimationFrameDeltaForMove delta ->
            ( { model
                | network =
                    Network.animateAddresses delta model.network
                        |> Network.animateTxs delta
              }
            , [ RepositionTooltipEffect ]
            )

        UserClickedAddressExpandHandle id direction ->
            Dict.get id model.network.addresses
                |> Maybe.map
                    (\address ->
                        if expandHandleAllowed address then
                            expandAddress uc address direction model

                        else
                            ( model
                            , TxTracingThroughService id (address.exchange |> Maybe.Extra.orElse address.actor)
                                |> InfoError
                                |> ErrorEffect
                                |> List.singleton
                            )
                    )
                |> Maybe.withDefault (n model)

        UserClickedAddressExpandHandleInIoTable txId addressId direction index ->
            if Network.hasAddress addressId model.network then
                ( model, [ InternalEffect (InternalExpandSpecificTxAndAddress txId addressId direction index) ] )

            else
                let
                    ( eventualMessagesNew, mcmd ) =
                        model.eventualMessages
                            |> EventualMessages.addMessage
                                (Network.AddressIsLoaded addressId)
                                (InternalExpandSpecificTxAndAddress txId addressId direction index)

                    getAddressEffect =
                        InternalEffect
                            (UserClickedAddressCheckboxInTable addressId)

                    cmdEffect =
                        mcmd |> Maybe.map (CmdEffect >> List.singleton) |> Maybe.withDefault []
                in
                ( model
                    |> s_eventualMessages eventualMessagesNew
                , getAddressEffect :: cmdEffect
                )

        InternalExpandSpecificTxAndAddress txId addressId direction index ->
            Dict.get txId model.network.txs
                |> Maybe.andThen (Tx.getUtxoTx >> Maybe.map .raw)
                |> Maybe.map
                    (\utxo ->
                        let
                            config =
                                { addressId = addressId
                                , direction = direction
                                , indexSelection = WorkflowNextUtxoTx.Specific index
                                }
                        in
                        WorkflowNextUtxoTx.start config utxo
                            |> Workflow.mapEffect (WorkflowNextUtxoTx config Nothing)
                            |> Workflow.next
                            |> List.map ApiEffect
                            |> pair model
                    )
                |> Maybe.withDefault (n model)

        UserPressedArrowKey direction ->
            case model.selection of
                SelectedAddress id ->
                    Dict.get id model.network.addresses
                        |> Maybe.map
                            (\address ->
                                case getTxs address direction of
                                    Txs _ ->
                                        focusNeighborAddress uc id direction model

                                    _ ->
                                        updateInternally uc (UserClickedAddressExpandHandle id direction) model
                            )
                        |> Maybe.withDefault (n model)

                _ ->
                    n model

        UserPressedArrowKeyUp ->
            case model.selection of
                SelectedAddress id ->
                    focusVerticalNeighborAddress uc id True model

                _ ->
                    n model

        UserPressedArrowKeyDown ->
            case model.selection of
                SelectedAddress id ->
                    focusVerticalNeighborAddress uc id False model

                _ ->
                    n model

        UserClickedAddress id ->
            if addsToSelection model || model.pointerTool == Select then
                toggleMultiSelect model (MSelectedAddress id)
                    |> n

            else if not (Update.networkServed uc (Id.network id)) then
                -- a faded node of a switched-off network: its URL would not
                -- parse (the router only knows served networks) and its details
                -- would 403, so select it in place and leave it at that
                selectAddress id model

            else
                ( model
                , Route.addressRoute
                    { network = Id.network id
                    , address = Id.id id
                    }
                    |> NavPushRouteEffect
                    |> List.singleton
                )

        UserClickedCrosschainAddress id ->
            loadAddress False id model

        UserClickedAddressCheckboxInTable id ->
            userClickedAddressCheckboxInTable Auto id model

        UserClickedAllAddressCheckboxInTable dir ->
            case model.details of
                Just (TxDetails _ data) ->
                    let
                        t =
                            case dir of
                                Incoming ->
                                    data.outputsTable

                                Outgoing ->
                                    data.inputsTable

                        network =
                            data.tx |> Tx.getNetwork

                        idsTable =
                            InfiniteTable.getPage t
                                |> List.filterMap (Tx.ioToId network)

                        allChecked =
                            idsTable
                                |> List.all (flip Dict.member model.network.addresses)

                        deleteAcc aId ( m, eff ) =
                            removeAddress aId m |> Tuple.mapSecond ((++) eff)

                        addAcc aId ( m, eff ) =
                            loadAddress True aId m |> Tuple.mapSecond ((++) eff)
                    in
                    if allChecked then
                        idsTable
                            |> List.filter (flip Dict.member model.network.addresses)
                            |> List.foldl deleteAcc (n model)

                    else
                        idsTable
                            |> List.filter (flip Dict.member model.network.addresses >> not)
                            |> List.foldl addAcc (n model)

                _ ->
                    n model

        UserClickedTx id ->
            userClickedTx uc id model

        UserClickedRemoveAddressFromGraph id ->
            removeAddress id model

        InternalConversionLoopAddressesLoaded keepPositionOf conv ->
            n { model | network = arrangeConversion model.config.snapToGrid keepPositionOf conv model.network }

        BrowserGotConversionLoop keepPositionOf txA conversion tx ->
            let
                posA =
                    txA |> Tx.toFinalCoords

                ( ( ntx, nn ), newTx ) =
                    case Dict.get (Tx.getTxId tx) model.network.txs of
                        Just oldTx ->
                            ( ( oldTx, model.network ), False )

                        Nothing ->
                            ( Network.addTxWithPosition model.config (Fixed posA.x (posA.y + 2)) tx model.network, True )

                -- Order the two txs into (from leg, to leg).
                --
                -- Decided by matching txA against the OUTPUT leg, the same test
                -- BrowserGotConversions already uses to pick which leg to fetch:
                -- network first, then the sub-tx id. Matching the INPUT leg
                -- instead is not equivalent, because txA is often the tx the
                -- user opened by its BARE HASH while fromAssetTransfer names a
                -- sub-transfer of it -- `<hash>` never equals `<hash>_T60`. That
                -- fell through to the else branch and declared the source tx to
                -- be the output leg, which put a bnb tx on the ethereum side and
                -- rendered the edge as "BNB-USDT / ETH-BNB" (ConversionEdge.init
                -- reads its labels off the loaded txs, not off the conversion).
                --
                -- It stayed hidden while THORChain was the only bridge: its
                -- native deposits name `_I<root trace>`, which IS the base tx
                -- id, so the old comparison happened to hold.
                ( inputTx, outputTx ) =
                    if isOutputLegOf conversion (Tx.getRawTx txA) then
                        ( ntx, txA )

                    else
                        ( txA, ntx )

                -- laid out right away, with the addresses already loaded,
                -- so the new leg does not show up somewhere else first; the
                -- addresses still loading are put next to their leg where it
                -- now is, and the layout runs again once they are there
                nnn =
                    nn
                        |> Network.addConversion conversion inputTx outputTx
                        |> Network.updateTx inputTx.id (s_conversionType (Just Tx.InputLegConversion))
                        |> Network.updateTx outputTx.id (s_conversionType (Just Tx.OutputLegConversion))
                        |> arrangeConversion model.config.snapToGrid keepPositionOf conversion

                nFromAddress =
                    Data.normalizeIdentifier conversion.fromNetwork conversion.fromAddress

                nToAddress =
                    Data.normalizeIdentifier conversion.toNetwork conversion.toAddress

                eventualMsg =
                    Network.AndCondition
                        [ Network.AddressIsLoaded (Id.init conversion.fromNetwork nFromAddress)
                        , Network.AddressIsLoaded (Id.init conversion.toNetwork nToAddress)
                        , Network.OrCondition (inputTx |> Tx.getOutputAddressIds |> List.map Network.AddressIsLoaded)
                        , Network.OrCondition (outputTx |> Tx.getInputAddressIds |> List.map Network.AddressIsLoaded)
                        ]

                ( eventualMessagesNew, mcmd ) =
                    model.eventualMessages
                        |> EventualMessages.addMessage eventualMsg (InternalConversionLoopAddressesLoaded keepPositionOf conversion)

                -- where the legs are once laid out
                legCoords tx_ =
                    Dict.get tx_.id nnn.txs
                        |> Maybe.withDefault tx_
                        |> Tx.toFinalCoords
            in
            if Tx.getTxId tx == txA.id then
                -- never pair a leg with itself
                n model

            else
                (model
                    |> s_network nnn
                    |> s_eventualMessages eventualMessagesNew
                )
                    |> checkSelection uc
                    |> and
                        (if newTx then
                            autoLoadAddresses False ntx

                         else
                            n
                        )
                    |> and (loadBridgeRoute keepPositionOf conversion (legCoords inputTx) (legCoords outputTx))
                    |> Tuple.mapSecond ((++) (mcmd |> Maybe.map (CmdEffect >> List.singleton) |> Maybe.withDefault []))

        BrowserGotConversions keepPositionOf tx conversions ->
            -- a sub-tx id gets only its own conversions, a bare hash every conversion
            -- of the tx (legs are other sub-txs): check which leg `tx` is
            let
                txid =
                    Tx.getTxIdForTx tx

                -- a bridge whose token is not in the registry is drawn from its
                -- row, if the graph can show both of its networks. Only once the
                -- statistics say so: a row noted now is not drawn later, but one
                -- drawn to a network the backend does not serve would request
                -- its address there and lose its note
                drawnFromRow c =
                    ConversionEdge.drawsFromRow c
                        && Update.networkConfirmedServed uc c.fromNetwork
                        && Update.networkConfirmedServed uc c.toNetwork

                -- a bridge with a leg still `pending` or `unknown` has no leg tx
                -- to pair, whatever its flags say: it is a note
                halfRow c =
                    (c.conversionType == Api.Data.ExternalConversionConversionTypeBridgeTx)
                        && not (ConversionEdge.known c.fromAssetTransfer && ConversionEdge.known c.toAssetTransfer)

                isNote c =
                    (not c.toIsSupportedAsset || not c.fromIsSupportedAsset || halfRow c) && not (drawnFromRow c)

                unsupported =
                    conversions
                        |> List.filter isNote
                        |> List.map
                            (\c ->
                                { toAddress = c.toAddress
                                , toNetwork = c.toNetwork
                                , fromChain = ConversionEdge.namedSourceChain c
                                , conversionType = c.conversionType
                                , protocol = c.protocol
                                }
                            )

                supportedConversions =
                    conversions
                        |> List.filter (\c -> c.toIsSupportedAsset && c.fromIsSupportedAsset && not (halfRow c))

                networkWithFlag =
                    if List.isEmpty unsupported then
                        model.network

                    else
                        -- added to what the tx already has: a leg's conversions
                        -- can arrive in more than one answer
                        Network.updateTx txid (\t -> { t | unsupportedConversions = List.Extra.unique (t.unsupportedConversions ++ unsupported) }) model.network

                modelWithFlag =
                    { model | network = networkWithFlag }

                isLeg =
                    ConversionEdge.isLegTx (Tx.getRawTx tx)

                fetch id continuation =
                    continuation
                        |> Api.GetConversionLegEffect
                            { currency = Id.network id
                            , txHash = Id.id id
                            }
                        |> ApiEffect

                -- a bridge drawn as a note still gets the route of the side
                -- it knows, beside that side's leg (or, not on the graph, the
                -- tx answered): no edge, the note stays
                notedBridges =
                    conversions
                        |> List.filter (\c -> c.conversionType == Api.Data.ExternalConversionConversionTypeBridgeTx && isNote c)

                loadNotedRoute c =
                    let
                        at network transfer =
                            ConversionEdge.findLegTx network transfer model.network.txs
                                |> Maybe.withDefault tx
                                |> Tx.toFinalCoords
                    in
                    and (loadBridgeRoute keepPositionOf c (at c.fromNetwork c.fromAssetTransfer) (at c.toNetwork c.toAssetTransfer))
            in
            supportedConversions
                |> List.foldl
                    (\conversion ( aggm, effects ) ->
                        let
                            withLeg network transfer continuation =
                                case ConversionEdge.findLegTx network transfer aggm.network.txs of
                                    Just leg ->
                                        updateByMsg uc (continuation (Tx.getRawTx leg)) aggm

                                    Nothing ->
                                        ( aggm, [ fetch (Id.init network transfer) continuation ] )

                            ( nextModel, eff ) =
                                if isLeg conversion.toNetwork conversion.toAssetTransfer then
                                    withLeg conversion.fromNetwork conversion.fromAssetTransfer (BrowserGotConversionLoop keepPositionOf tx conversion)

                                else if isLeg conversion.fromNetwork conversion.fromAssetTransfer then
                                    withLeg conversion.toNetwork conversion.toAssetTransfer (BrowserGotConversionLoop keepPositionOf tx conversion)

                                else
                                    -- whole-tx answer: `tx` is no leg; the input leg drives the pairing
                                    withLeg conversion.fromNetwork conversion.fromAssetTransfer (BrowserGotConversionInputLeg keepPositionOf tx conversion)
                        in
                        ( nextModel, effects ++ eff )
                    )
                    ( modelWithFlag, [] )
                |> drawConversionsFromRows keepPositionOf tx (List.filter drawnFromRow conversions)
                |> (\start -> List.foldl loadNotedRoute start notedBridges)

        BrowserGotConversionInputLeg keepPositionOf anchor conversion tx ->
            let
                pos =
                    anchor |> Tx.toFinalCoords

                -- only the input leg we asked for may continue; any other answer
                -- would re-request forever or pair a leg with itself
                isInputLeg =
                    ConversionEdge.isLegTx tx conversion.fromNetwork conversion.fromAssetTransfer

                ( ( legTx, nn ), newTx ) =
                    case Dict.get (Tx.getTxId tx) model.network.txs of
                        Just oldTx ->
                            ( ( oldTx, model.network ), False )

                        Nothing ->
                            ( Network.addTxWithPosition model.config (Fixed pos.x (pos.y + 2)) tx model.network, True )
            in
            if not isInputLeg then
                n model

            else
                model
                    |> s_network nn
                    |> updateByMsg uc (BrowserGotConversions keepPositionOf legTx [ conversion ])
                    |> and
                        (if newTx then
                            autoLoadAddresses False legTx

                         else
                            n
                        )

        BrowserGotTx ({ requestedTxHash } as loadTxConfig) tx ->
            let
                txId =
                    Tx.getTxId tx

                network =
                    Id.network txId

                -- account txs are keyed by the served {hash}_I{n} identifier;
                -- a selection pending on the requested bare hash (deep link,
                -- search) would miss that key forever and the details panel
                -- would never open — re-point it at the served id
                modelWithSelection =
                    if
                        (Id.id txId /= requestedTxHash)
                            && (model.selection == WillSelectTx (Id.init network requestedTxHash))
                    then
                        s_selection (WillSelectTx txId) model

                    else
                        model
            in
            if Dict.member txId modelWithSelection.network.txs then
                checkSelection uc modelWithSelection

            else if Data.isAccountLike network && Id.id txId /= requestedTxHash && Tx.isZeroValueTx tx then
                -- a tx hash without subtx id part was requested
                ( modelWithSelection
                , BrowserGotTxFlow loadTxConfig tx
                    |> Api.ListTxFlowsEffect
                        { currency = network
                        , txHash = requestedTxHash
                        , includeZeroValueSubTxs = False
                        , pagesize = Just 1
                        , token_currency = Nothing
                        , nextpage = Nothing
                        }
                    |> ApiEffect
                    |> List.singleton
                )
                    |> and (selectTx txId)

            else
                browserGotTx uc loadTxConfig tx modelWithSelection

        BrowserGotRouteTx generation keepPositionOf conversion config tx ->
            if generation == model.generation then
                browserGotRouteTx uc keepPositionOf conversion config tx model

            else
                -- requested for a graph since replaced (a file, Restart)
                n model

        BrowserGotTxFlow loadTxConfig originalTx txs ->
            txs.nextPage
                |> Maybe.map
                    (\_ ->
                        browserGotTx uc loadTxConfig originalTx model
                    )
                |> Maybe.Extra.orElseLazy
                    (\_ ->
                        txs.txs
                            |> List.head
                            |> Maybe.map
                                (\tx ->
                                    n model
                                        |> and (selectTx (Tx.getTxId tx))
                                        |> and (browserGotTx uc loadTxConfig tx)
                                )
                    )
                |> Maybe.Extra.withDefaultLazy
                    (\_ ->
                        browserGotTx uc loadTxConfig originalTx model
                    )

        UserClickedSelectionTool ->
            n
                { model
                    | pointerTool =
                        if model.pointerTool == Select then
                            Drag

                        else
                            Select
                }

        ChangedDisplaySettingsMsg submsg ->
            case submsg of
                UserClickedToggleSnapToGrid ->
                    -- handled Upstream
                    n model

                UserClickedToggleShowTxTimestamp ->
                    -- handled Upstream
                    n model

                UserClickedToggleDatesInUserLocale ->
                    -- handled Upstream
                    n model

                UserClickedToggleShowTimeZoneOffset ->
                    -- handled Upstream
                    n model

                UserClickedToggleValueDisplay ->
                    -- handled Upstream
                    n model

                UserClickedToggleBothValueDisplay ->
                    -- handled Upstream
                    n model

                UserClickedToggleValueDetail ->
                    -- handled Upstream
                    n model

                UserClickedToggleShowHash ->
                    -- handled Upstream
                    n model

                UserClickedToggleAvoidOverlapingNodes ->
                    -- handled Upstream
                    n model

                UserClickedToggleHighlightClusterFriends ->
                    -- handled Upstream
                    n model

                UserClickedToggleDisplaySettings ->
                    let
                        choosenHc =
                            Settings

                        nhcm =
                            toolbarHovercardTypeToId choosenHc
                                |> Hovercard.init
                                |> mapFirst (\hcm -> model |> s_toolbarHovercard (Just ( choosenHc, hcm )))
                                |> mapSecond
                                    (Cmd.map
                                        ToolbarHovercardMsg
                                        >> CmdEffect
                                        >> List.singleton
                                    )
                    in
                    case model.toolbarHovercard of
                        Nothing ->
                            nhcm

                        Just ( Settings, _ ) ->
                            n { model | toolbarHovercard = Nothing }

                        _ ->
                            nhcm

        ToolbarHovercardMsg hcMsg ->
            model.toolbarHovercard
                |> Maybe.map
                    (\( hovercardId, hc ) ->
                        Hovercard.update hcMsg hc
                            |> mapFirst (\hcm -> model |> s_toolbarHovercard (Just ( hovercardId, hcm )))
                            |> mapSecond
                                (Cmd.map
                                    ToolbarHovercardMsg
                                    >> CmdEffect
                                    >> List.singleton
                                    >> (if hovercardId == Annotation then
                                            flip (++) [ focusAnnotationLabel ]

                                        else
                                            identity
                                       )
                                )
                    )
                |> Maybe.withDefault (n model)

        UserToggleAnnotationSettings ->
            let
                choosenHc =
                    Annotation

                nhcm =
                    toolbarHovercardTypeToId choosenHc
                        |> Hovercard.init
                        |> mapFirst (\hcm -> model |> s_toolbarHovercard (Just ( choosenHc, hcm )))
                        |> mapSecond
                            (Cmd.map
                                ToolbarHovercardMsg
                                >> CmdEffect
                                >> List.singleton
                            )
            in
            case model.toolbarHovercard of
                Nothing ->
                    nhcm

                Just ( Annotation, _ ) ->
                    n { model | toolbarHovercard = Nothing }

                _ ->
                    nhcm

        UserOpensTxAnnotationDialog id ->
            let
                ( mn, effn ) =
                    selectTx id model

                ( resultModel, eff ) =
                    toolbarHovercardTypeToId Annotation
                        |> Hovercard.init
                        |> mapFirst (\hcm -> mn |> s_toolbarHovercard (Just ( Annotation, hcm )))
                        |> mapSecond
                            (Cmd.map
                                ToolbarHovercardMsg
                                >> CmdEffect
                                >> List.singleton
                            )
            in
            ( resultModel, effn ++ eff )

        UserOpensAddressAnnotationDialog id ->
            let
                ( mn, effn ) =
                    selectAddress id model

                ( resultModel, eff ) =
                    toolbarHovercardTypeToId Annotation
                        |> Hovercard.init
                        |> mapFirst (\hcm -> mn |> s_toolbarHovercard (Just ( Annotation, hcm )))
                        |> mapSecond
                            (Cmd.map
                                ToolbarHovercardMsg
                                >> CmdEffect
                                >> List.singleton
                            )
            in
            ( resultModel, effn ++ eff )

        WorkflowNextUtxoTx config neighborId wm ->
            WorkflowNextUtxoTx.update config wm
                |> flip (handleWorkflowNextUtxo uc config neighborId) model

        WorkflowNextTxByTime config neighborId wm ->
            WorkflowNextTxByTime.update config wm
                |> flip (handleWorkflowNextTxByTime uc config neighborId) model

        WorkflowNextUtxoTxPrefetch config wm ->
            WorkflowNextUtxoTx.update config wm
                |> flip (handlePrefetchWorkflowNextUtxo config) model

        WorkflowNextTxByTimePrefetch config wm ->
            WorkflowNextTxByTime.update config wm
                |> flip (handlePrefetchWorkflowNextTxByTime config) model

        BrowserGotPrefetchedAddressData id data ->
            n { model | prefetchedAddresses = Dict.insert id data model.prefetchedAddresses }

        BrowserGotTagSummaries includesBestClusterTag data ->
            List.foldl
                (\( id, ts ) ->
                    addTagSummaryToModel includesBestClusterTag id ts
                        |> and
                )
                (n model)
                data

        BrowserGotTagSummary includesBestClusterTag id data ->
            addTagSummaryToModel includesBestClusterTag id data model

        BrowserGotClusterTagsProbe id hasClusterTags ->
            if hasClusterTags then
                let
                    updatedTagSummaries =
                        upsertTagSummary id HasClusterTagsOnlyButNoDirect model.tagSummaries
                in
                ( { model | tagSummaries = updatedTagSummaries }
                    |> updateTagDataOnAddress id
                , []
                )

            else
                n model

        BrowserGotAddressesTags _ data ->
            let
                isExchange =
                    (==) (Just TagSummary.exchangeCategory)

                updateHasTags ( id, tag ) =
                    Dict.update id
                        (Maybe.map
                            (\curr ->
                                case ( curr, tag ) of
                                    ( HasTagSummaries _, _ ) ->
                                        curr

                                    ( HasTagSummaryWithCluster _, _ ) ->
                                        curr

                                    ( HasTagSummaryWithoutCluster _, _ ) ->
                                        curr

                                    ( HasTagSummaryOnlyWithCluster _, _ ) ->
                                        curr

                                    ( NoTagsWithoutCluster, _ ) ->
                                        curr

                                    ( HasTags withExchangeTag, Just { category } ) ->
                                        withExchangeTag
                                            || isExchange category
                                            |> HasTags

                                    ( _, Just { category } ) ->
                                        if isExchange category then
                                            HasExchangeTagOnly

                                        else
                                            curr
                                                == HasExchangeTagOnly
                                                |> HasTags

                                    ( LoadingTags, Nothing ) ->
                                        NoTags

                                    ( NoTags, Nothing ) ->
                                        NoTags

                                    ( _, Nothing ) ->
                                        curr
                            )
                        )

                tagSummaries =
                    data
                        |> List.foldl updateHasTags model.tagSummaries

                updatedModel =
                    { model | tagSummaries = tagSummaries }
                        |> (\m ->
                                data
                                    |> List.map Tuple.first
                                    |> Set.fromList
                                    |> Set.foldl updateTagDataOnAddress m
                           )
            in
            ( updatedModel, [] )

        UserClickedToolbarDeleteIcon ->
            deleteSelection model

        UserClickedContextMenuDeleteIcon menuType ->
            case menuType of
                ContextMenu.AddressContextMenu _ ->
                    -- removeAddress id model
                    deleteSelection model

                ContextMenu.TransactionContextMenu _ ->
                    -- removeTx id model
                    deleteSelection model

                ContextMenu.AddressIdChevronActions _ ->
                    n model

                ContextMenu.TransactionIdChevronActions _ ->
                    n model

        BrowserGotBulkAddresses generation addresses ->
            if generation == model.generation then
                -- only a loaded graph asks for these (see fromDeserialized): its
                -- addresses are on the graph already, where the file put them, so
                -- keep the view the load fitted instead of panning to each one
                addresses
                    |> List.foldl
                        (\address mod ->
                            and (browserGotAddressData uc (Id.init address.currency address.address) Auto address) mod
                        )
                        (n model)
                    |> Tuple.mapFirst (s_transform model.transform)

            else
                -- requested for a graph since replaced (a file, Restart)
                n model

        BrowserGotBulkTxs deserializing txs ->
            if deserializing.generation == model.generation then
                browserGotBulkTxs uc deserializing txs model

            else
                -- requested for a graph since replaced (a file, Restart)
                n model

        UserClickedOpenGraph ->
            ( model
            , Ports.deserialize ()
                |> CmdEffect
                |> List.singleton
            )

        UserInputsAnnotation ids str ->
            n { model | annotations = List.foldl (\id ann -> Annotations.setLabel id str ann) model.annotations ids }

        UserSelectsAnnotationColor ids clr ->
            n { model | annotations = List.foldl (\id ann -> Annotations.setColor id clr ann) model.annotations ids }

        UserPushesLeftMouseButtonOnConversionNode key coords ->
            -- the curve re-routes through the icon (View.Pathfinder.ConversionEdge.layout)
            case ( model.dragging, model.transform.state ) of
                ( NoDragging, Transform.Settled _ ) ->
                    n
                        { model
                            | draggingConversionNode =
                                Just
                                    { key = key
                                    , start = coords
                                    , baseOffset = conversionNodeOffset key model
                                    }
                        }

                _ ->
                    n model

        UserPushesLeftMouseButtonOnAggEdgeLabel key currentOffset coords ->
            -- Start dragging the mid-edge value label. The baseline is the
            -- offset the label is *currently rendered at* (so the label
            -- stays under the cursor even if it was auto-placed away from
            -- the geometric midpoint).
            case ( model.dragging, model.transform.state ) of
                ( NoDragging, Transform.Settled _ ) ->
                    n
                        { model
                            | draggingAggEdgeLabel =
                                Just
                                    { key = key
                                    , start = coords
                                    , baseOffset = currentOffset
                                    }
                        }

                _ ->
                    n model

        UserOpensContextMenu coordsNew cmtype ->
            case model.contextMenu of
                Nothing ->
                    { model | contextMenu = Just ( coordsNew, cmtype ) }
                        |> selectFromContextMenu cmtype

                Just ( coords, type_ ) ->
                    let
                        distance =
                            sqrt
                                ((coords.x - coordsNew.x) ^ 2 + (coords.y - coordsNew.y) ^ 2)
                    in
                    if ContextMenu.isContextMenuTypeEqual type_ cmtype && distance < 50.0 then
                        n { model | contextMenu = Nothing }
                        -- close on second click

                    else
                        { model | contextMenu = Just ( coordsNew, cmtype ) }
                            |> selectFromContextMenu cmtype

        UserClosesContextMenu ->
            n { model | contextMenu = Nothing, helpDropdownOpen = False }

        UserClickedShowLegend ->
            n model

        UserClickedShowShortcuts ->
            n model

        UserClickedToggleHelpDropdown ->
            n (model |> s_helpDropdownOpen (model.helpDropdownOpen |> not))

        UserClickedContextMenuOpenInNewTab cm ->
            case model.selection of
                MultiSelect selections ->
                    -- the whole selection, positions and notes included, as a
                    -- .gs handed over to the new tab
                    ( { model | contextMenu = Nothing }
                    , [ Pathfinder.encodeSelection selections model
                            |> Ports.openGraphInNewTab
                            |> CmdEffect
                      ]
                    )

                _ ->
                    openInNewTab cm model

        UserClickedContextMenuIdToClipboard cm ->
            ( model
            , (case cm of
                ContextMenu.AddressContextMenu id ->
                    Id.id id

                ContextMenu.TransactionContextMenu id ->
                    case Id.id id |> parseTxIdentifier of
                        Nothing ->
                            Id.id id

                        Just (GTx.External hash) ->
                            hash

                        Just (GTx.Internal hash _) ->
                            hash

                        Just (GTx.Token hash _) ->
                            hash

                ContextMenu.TransactionIdChevronActions id ->
                    case Id.id id |> parseTxIdentifier of
                        Nothing ->
                            Id.id id

                        Just (GTx.External hash) ->
                            hash

                        Just (GTx.Internal hash _) ->
                            hash

                        Just (GTx.Token hash _) ->
                            hash

                ContextMenu.AddressIdChevronActions id ->
                    Id.id id
              )
                |> Ports.toClipboard
                |> CmdEffect
                |> List.singleton
            )

        UserClickedContextMenuAlignHorizontally ->
            case model.selection of
                MultiSelect selections ->
                    let
                        position sel =
                            case sel of
                                MSelectedAddress id ->
                                    Dict.get id model.network.addresses
                                        |> Maybe.map (\a -> ( sel, a.x, A.getTo a.y ))

                                MSelectedTx id ->
                                    Dict.get id model.network.txs
                                        |> Maybe.map (\tx -> ( sel, tx.x, A.getTo tx.y ))

                        -- Selected nodes that share a column cannot share a row.
                        -- Rank each node within its column, top to bottom, and
                        -- align the nodes of equal rank with each other. Putting
                        -- them all on one row left the overlap pass to restack
                        -- each column below that row in id order, so a selection
                        -- whose rows already lined up moved down and got shuffled.
                        -- "Same column" is the overlap pass's own test (closer
                        -- than nodeXOffset), so nodes off the grid count too.
                        ranked =
                            selections
                                |> List.filterMap position
                                |> List.sortBy (\( _, _, y ) -> y)
                                |> List.Extra.mapAccuml
                                    (\above ( sel, x, y ) ->
                                        ( x :: above
                                        , ( List.Extra.count (\ax -> abs (ax - x) < nodeXOffset) above, sel, y )
                                        )
                                    )
                                    []
                                |> Tuple.second

                        median ys =
                            let
                                sorted =
                                    List.sort ys

                                len =
                                    List.length sorted

                                at i =
                                    List.drop i sorted |> List.head |> Maybe.withDefault 0
                            in
                            if modBy 2 len == 1 then
                                at (len // 2)

                            else
                                (at (len // 2 - 1) + at (len // 2)) / 2

                        -- The median row of each rank, but at least a row below
                        -- the rank above: with uneven columns a lower rank's
                        -- median can lie above a higher one's, which would swap
                        -- the nodes of a column and move them again next time.
                        rowOfRank =
                            ranked
                                |> List.foldl
                                    (\( rank, _, y ) ->
                                        Dict.update rank (Maybe.withDefault [] >> (::) y >> Just)
                                    )
                                    Dict.empty
                                |> Dict.foldl
                                    (\rank ys ( rows, above ) ->
                                        let
                                            row =
                                                above
                                                    |> Maybe.map ((+) nodeYOffset >> max (median ys))
                                                    |> Maybe.withDefault (median ys)
                                        in
                                        ( Dict.insert rank row rows, Just row )
                                    )
                                    ( Dict.empty, Nothing )
                                |> Tuple.first

                        moveToRow ( rank, sel, y ) net =
                            let
                                row =
                                    Dict.get rank rowOfRank |> Maybe.withDefault y
                            in
                            case sel of
                                MSelectedAddress id ->
                                    Network.updateAddress id (Node.setY row) net

                                MSelectedTx id ->
                                    Network.updateTx id (Node.setY row) net

                        -- The aligned nodes stay put; whatever they now overlap
                        -- moves out of the way. Otherwise an unselected node in
                        -- the same column just above the median row pushes the
                        -- aligned node back off it.
                        selectedIds =
                            selections
                                |> List.map
                                    (\sel ->
                                        case sel of
                                            MSelectedAddress id ->
                                                id

                                            MSelectedTx id ->
                                                id
                                    )
                                |> Set.fromList

                        newNetwork =
                            List.foldl moveToRow model.network ranked
                                |> Network.resolveOverlapsExcept Network.Spacious selectedIds
                    in
                    n { model | network = newNetwork, contextMenu = Nothing }

                _ ->
                    n { model | contextMenu = Nothing }

        UserClickedToggleTracingMode ->
            (case model.config.tracingMode of
                TransactionTracingMode ->
                    AggregateTracingMode

                AggregateTracingMode ->
                    TransactionTracingMode
            )
                |> flip setTracingMode model

        InternalPathfinderAddedAddress _ ->
            -- Handled by the shell; see appLevelOutMsgs.
            n model

        UserClickedConversionEdge id _ ->
            model
                |> selectConversionEdge id

        UserMovesMouseOverConversionEdge id conv ->
            if model.hovered == HoveredConversionEdge id then
                n model

            else
                let
                    unhovered =
                        unhover model

                    txid1 =
                        ConversionEdge.getInputTransferId conv

                    txid2 =
                        ConversionEdge.getOutputTransferId conv
                in
                ( { unhovered
                    | network =
                        Network.updateConversionEdge id (s_hovered True) unhovered.network
                            |> Network.updateTx txid1 (s_hovered True)
                            |> Network.updateTx txid2 (s_hovered True)
                    , hovered = HoveredConversionEdge id
                  }
                , []
                )

        UserMovesMouseOutConversionEdge id conv ->
            let
                uhm =
                    unhover model

                newModel =
                    { uhm
                        | network =
                            uhm.network
                                |> Network.updateTx (ConversionEdge.getOutputTransferId conv) (s_hovered False)
                                |> Network.updateTx (ConversionEdge.getInputTransferId conv) (s_hovered False)
                    }
            in
            ( case model.selection of
                SelectedConversionEdge selId ->
                    if selId == id then
                        model

                    else
                        newModel

                _ ->
                    newModel
            , []
            )

        UserClickedAggEdge id ->
            ( model
            , Route.aggEdgeRoute
                { network = Id.network <| first id
                , a = Id.id <| first id
                , b = Id.id <| second id
                }
                |> NavPushRouteEffect
                |> List.singleton
            )

        UserMovesMouseOverAggEdge id ->
            if model.hovered == HoveredAggEdge id then
                n model

            else
                let
                    hovered _ =
                        let
                            unhovered =
                                unhover model
                        in
                        { unhovered
                            | network = Network.updateAggEdge id (s_hovered True) unhovered.network
                            , hovered = HoveredAggEdge id
                        }
                in
                case model.details of
                    Just (RelationDetails rid _) ->
                        if id /= rid then
                            hovered () |> n

                        else
                            n model

                    _ ->
                        hovered () |> n

        UserMovesMouseOutAggEdge _ ->
            ( unhover model
            , []
            )

        InternalExportGraphTxsCompleted ->
            -- Handled by the shell; see appLevelOutMsgs.
            n model

        InternalChangedTxFilter id filter ->
            n { model | txsFilters = AssocList.insert id filter model.txsFilters }

        InternalHoveredQuickFilter qf ->
            qf
                |> Maybe.map TransactionFilter.getTxIdFromQuickFilter
                |> Maybe.map (flip handleTxHover model)
                |> Maybe.Extra.withDefaultLazy (\_ -> unhover model |> n)

        TransactionFilterMsg tm ->
            case model.details of
                Just (TxDetails tid txDetailsModel) ->
                    TransactionFilter.update tm txDetailsModel.subTxsTableFilter
                        |> mapFirst (flip s_subTxsTableFilter txDetailsModel >> TxDetails tid >> Just >> flip s_details model)
                        |> mapSecond (List.map TransactionFilterEffect)

                Just (AddressDetails aid addressDetailsModel) ->
                    case addressDetailsModel.txs of
                        RemoteData.Success txsModel ->
                            TransactionFilter.update tm txsModel.filter
                                |> mapFirst
                                    (flip s_filter txsModel
                                        >> RemoteData.Success
                                        >> flip s_txs addressDetailsModel
                                        >> AddressDetails aid
                                        >> Just
                                        >> flip s_details model
                                    )
                                |> mapSecond (List.map TransactionFilterEffect)

                        _ ->
                            n model

                Just (RelationDetails _ _) ->
                    -- ignore for now
                    -- we need a way of handling txfilter effects separately for a2b and b2a table
                    n model

                _ ->
                    n model

        TooltipMsg tm ->
            handleTooltipMsg tm model

        RepositionTooltip ->
            ( model
            , Tooltip.reposition model.tooltip
                |> List.map TooltipEffect
            )


openInNewTab : ContextMenu.ContextMenuType -> Model -> ( Model, List Effect )
openInNewTab cm model =
    ( model
    , (case cm of
        ContextMenu.AddressContextMenu id ->
            Route.Network (Id.network id) (Route.Address (Id.id id) Nothing)

        ContextMenu.TransactionContextMenu id ->
            Route.Network (Id.network id) (Route.Tx (Id.id id))

        ContextMenu.TransactionIdChevronActions id ->
            Route.Network (Id.network id) (Route.Tx (Id.id id))

        ContextMenu.AddressIdChevronActions id ->
            Route.Network (Id.network id) (Route.Address (Id.id id) Nothing)
      )
        |> GlobalRoute.pathfinderRoute
        |> GlobalRoute.toUrl
        |> Ports.newTab
        |> CmdEffect
        |> List.singleton
    )


selectFromContextMenu : ContextMenu.ContextMenuType -> Model -> ( Model, List Effect )
selectFromContextMenu cmtype model =
    case model.selection of
        MultiSelect _ ->
            n model

        _ ->
            case cmtype of
                ContextMenu.AddressContextMenu id ->
                    selectAddress id model

                ContextMenu.TransactionContextMenu id ->
                    selectTx id model

                ContextMenu.AddressIdChevronActions _ ->
                    n model

                ContextMenu.TransactionIdChevronActions _ ->
                    n model


handleTooltipMsg : Tooltip.Msg TooltipType -> Model -> ( Model, List Effect )
handleTooltipMsg tm model =
    let
        ( tooltipModel, eff ) =
            Tooltip.update tm model.tooltip
    in
    ( { model | tooltip = tooltipModel }
    , List.map TooltipEffect eff
    )


{-| Adds every identifier of a multi-identifier paste to the graph, one search
request per term. The paste is recorded as `model.multiAdd` so that the terms
nothing could be added for -- no match, failed request, or too short to be an
identifier at all -- are reported once the last response is in; see
`settleMultiAddTerm`.
-}
multiSearch : String -> Model -> ( Model, List Effect )
multiSearch query model =
    let
        terms =
            Data.parseMultiIdentifierInput query
                |> List.Extra.unique

        tooShort =
            Data.splitMultiIdentifierInput query
                |> List.Extra.unique
                |> List.filter (\token -> not (List.member token terms))
    in
    if List.length terms > 1 then
        ( { model
            | multiAdd =
                Just
                    { pending = terms
                    , total = List.length terms + List.length tooShort
                    , added = 0
                    , notFound = []
                    , failed = []
                    , tooShort = tooShort
                    }
          }
        , terms
            |> List.map
                (\term ->
                    Pathfinder.SearchEffect
                        (Effect.Search.SearchEffect
                            { query = term
                            , currency = Nothing
                            , limit = Just 1
                            , config =
                                Api.defaultSearchConfig
                                    |> s_includeAddresses (Just True)
                                    |> s_includeTxs (Just True)
                                    |> s_includeActors (Just False)
                                    |> s_includeLabels (Just False)
                            , toMsg = Search.BrowserGotMultiSearchResult term
                            }
                        )
                )
        )

    else
        n model


type MultiAddOutcome
    = MultiAddAdded
    | MultiAddNotFound
    | MultiAddFailed


{-| Records what became of one term of a multi-identifier paste. Once no term
is pending any more the paste is closed and, if anything was skipped, a single
notification lists what and why. A term that belongs to no pending paste (a
late answer to a paste that has since been replaced, or an ordinary search
request that failed) changes nothing.
-}
settleMultiAddTerm : String -> MultiAddOutcome -> Model -> ( Model, List Effect )
settleMultiAddTerm term outcome model =
    case model.multiAdd of
        Just batch ->
            if List.member term batch.pending then
                let
                    settled =
                        case outcome of
                            MultiAddAdded ->
                                { batch | added = batch.added + 1 }

                            MultiAddNotFound ->
                                { batch | notFound = batch.notFound ++ [ term ] }

                            MultiAddFailed ->
                                { batch | failed = batch.failed ++ [ term ] }

                    remaining =
                        { settled | pending = List.Extra.remove term batch.pending }
                in
                if List.isEmpty remaining.pending then
                    ( { model | multiAdd = Nothing }
                    , multiAddSkippedNotification remaining
                    )

                else
                    n { model | multiAdd = Just remaining }

            else
                n model

        Nothing ->
            n model


{-| The notification closing a multi-identifier paste that could not add every
token: how many were skipped, and the tokens grouped by reason as details.
Nothing at all when every token made it onto the graph; an error when none did.

The view renders the message and every detail line with the same variables,
so the reasons are keys taking `{2}`, `{3}` and `{4}` while the message takes
`{0}` and `{1}`. Rendering happens in the view so the locale is the one the
user sees, not the one the update ran under.

-}
multiAddSkippedNotification : MultiAdd -> List Effect
multiAddSkippedNotification batch =
    let
        skipped =
            batch.total - batch.added

        reason key tokens =
            if List.isEmpty tokens then
                Nothing

            else
                Just key

        details =
            List.filterMap identity
                [ reason "multi-add-skipped-not-found" batch.notFound
                , reason "multi-add-skipped-failed" batch.failed
                , reason "multi-add-skipped-too-short" batch.tooShort
                ]

        variables =
            [ String.fromInt skipped
            , String.fromInt batch.total
            , String.join ", " batch.notFound
            , String.join ", " batch.failed
            , String.join ", " batch.tooShort
            ]

        notification =
            if batch.added == 0 then
                Notification.errorDefault

            else
                Notification.infoDefault
    in
    if skipped <= 0 then
        []

    else
        [ "multi-add-skipped-message"
            |> notification
            |> Notification.map (s_title (Just "multi-add-skipped-title"))
            |> Notification.map (s_variables variables)
            |> Notification.map (s_moreInfo details)
            |> Notification.map (s_showClose True)
            |> ShowNotificationEffect
        ]


exportGraph : ImageExport -> Maybe BBox -> Model -> ( Model, List Effect )
exportGraph imgExp bbox model =
    ( model.config
        |> s_hideForExport (Exporting <| not imgExp.keepSelectionHighlight)
        |> flip s_config model
        |> s_exportImage (Just (ExportingImage imgExp))
    , [ { filename = imgExp.filename
        , graphId = graphId
        , viewbox = bbox |> Maybe.map addMarginForExport
        , transparentBackground = imgExp.transparentBackground
        }
            |> Ports.exportGraph
            |> Pathfinder.CmdEffect
      ]
    )


endExportRendering : Model -> Model
endExportRendering model =
    model.config
        |> s_hideForExport NoExport
        |> flip s_config model


continueImageExport : Maybe BBox -> Model -> ( Model, List Effect )
continueImageExport bbox model =
    -- Resumes an image export after the BBox port round-trip. The port reply
    -- may arrive after the user has closed the export dialog; reading the
    -- export parameters from the model (instead of dialog config) lets the
    -- export proceed regardless.
    case model.exportImage of
        Just (PrepareImageForExport imgExp) ->
            exportGraph imgExp bbox model

        _ ->
            n model


finishImageExport : Maybe String -> Model -> ( Model, List Effect )
finishImageExport error model =
    let
        type_ =
            model.exportImage
                |> Maybe.map (getImageExport >> .fileFormat >> Dialog.exportFormatToString)
                |> Maybe.withDefault "image"
    in
    ( { model | exportImage = Nothing }
    , error
        |> Maybe.map
            (Notification.errorDefault
                >> Notification.map (s_title (Just "An error occurred"))
            )
        |> Maybe.withDefault
            (Notification.successDefault "check download folder"
                |> Notification.map (s_title (Just <| "generating " ++ type_ ++ " success"))
                |> Notification.map (s_isEphemeral True)
                |> Notification.map (s_showClose False)
                |> Notification.map (s_removeDelayMs 4000.0)
            )
        |> ShowNotificationEffect
        |> List.singleton
    )


browserGotTx : Update.Config -> AddingTxConfig -> Api.Data.Tx -> Model -> ( Model, List Effect )
browserGotTx uc { pos, loadAddresses, autoLinkInTraceMode } tx model =
    if Dict.member (Tx.getTxId tx) model.network.txs then
        n model

    else
        let
            ( newTx, newNetwork ) =
                Network.addTxWithPosition model.config pos tx model.network
        in
        model
            |> s_network newNetwork
            |> checkSelection uc
            |> and
                (if loadAddresses then
                    autoLoadAddresses autoLinkInTraceMode newTx

                 else
                    n
                )
            |> and (autoLoadConversions Set.empty newTx)


addFeeRows : Update.Config -> Id -> List Api.Data.TxAccount -> List Api.Data.TxAccount
addFeeRows uc addressId =
    List.concatMap
        (\tx ->
            tx
                :: (tx.fee
                        |> Maybe.map
                            (\fee ->
                                if tx.fromAddress == Id.id addressId then
                                    [ { tx
                                        | value = Data.negateValues fee
                                        , toAddress = Locale.string uc.locale "fee"
                                      }
                                    ]

                                else
                                    []
                            )
                        |> Maybe.withDefault []
                   )
        )


{-| Normalize address txs to account tx schema
-}
mergeAddressTxsAndTxs : Update.Config -> String -> List Api.Data.AddressTxUtxo -> List ( String, Api.Data.Tx ) -> List Api.Data.TxAccount
mergeAddressTxsAndTxs uc address addressTxs txs =
    let
        dict =
            Dict.fromList txs
    in
    addressTxs
        |> List.filterMap
            (\addressTx ->
                Dict.get addressTx.txHash dict
                    |> Maybe.andThen
                        (\t ->
                            case t of
                                Api.Data.TxTxUtxo tx ->
                                    Just <| normalizeUtxo tx

                                Api.Data.TxTxAccount _ ->
                                    Nothing
                        )
                    |> Maybe.map
                        (\{ inputs, outputs } ->
                            let
                                sumInputs =
                                    Dict.values inputs
                                        |> List.map .values
                                        |> Data.sumValues

                                addressTxPortion =
                                    toFloat addressTx.value.value / toFloat sumInputs.value
                            in
                            if addressTx.value.value > 0 then
                                let
                                    inputToTxAccount : ( Id, Io ) -> Api.Data.TxAccount
                                    inputToTxAccount ( addr, io ) =
                                        { contractCreation = Nothing
                                        , currency = addressTx.currency
                                        , fromAddress = Id.id addr
                                        , height = addressTx.height
                                        , identifier = ""
                                        , isExternal = Nothing
                                        , network = addressTx.currency
                                        , timestamp = addressTx.timestamp
                                        , toAddress = address
                                        , tokenTxId = Nothing
                                        , txHash = addressTx.txHash
                                        , txType = "utxo"
                                        , value = Data.mulValues addressTxPortion io.values
                                        , fee = Nothing
                                        }
                                in
                                inputs
                                    |> Dict.toList
                                    |> List.map inputToTxAccount

                            else
                                let
                                    sumOutputs =
                                        Dict.values outputs
                                            |> List.map .values
                                            |> Data.sumValues

                                    fee =
                                        Data.subValues sumInputs sumOutputs

                                    outputToTxAccount : ( Id, Io ) -> Api.Data.TxAccount
                                    outputToTxAccount ( addr, io ) =
                                        { contractCreation = Nothing
                                        , currency = addressTx.currency
                                        , fromAddress = address
                                        , height = addressTx.height
                                        , identifier = ""
                                        , isExternal = Nothing
                                        , network = addressTx.currency
                                        , timestamp = addressTx.timestamp
                                        , toAddress = Id.id addr
                                        , tokenTxId = Nothing
                                        , txHash = addressTx.txHash
                                        , txType = "utxo"
                                        , value = Data.mulValues addressTxPortion io.values
                                        , fee = Nothing
                                        }
                                in
                                outputs
                                    |> Dict.toList
                                    |> List.map outputToTxAccount
                                    |> flip (++)
                                        [ outputToTxAccount
                                            ( Locale.string uc.locale "fee"
                                                |> Id.init addressTx.currency
                                            , { address = Nothing
                                              , values = fee
                                              , aggregatesN = 1
                                              }
                                            )
                                        ]
                        )
            )
        |> List.concat


checkAllTxs : Update.Config -> Maybe Id -> List Id -> Model -> ( Model, List Effect )
checkAllTxs uc addressId txIds model =
    let
        allChecked =
            txIds
                |> List.all (flip Dict.member model.network.txs)

        addOrRemoveAcc txId =
            and (addOrRemoveTx addressId txId)

        notify message =
            String.fromInt
                >> List.singleton
                >> Locale.interpolated uc.locale message
                >> Notification.infoDefault
                >> Notification.map (s_isEphemeral True)
                >> Notification.map (s_showClose False)
                >> ShowNotificationEffect
                >> List.singleton
    in
    if allChecked then
        txIds
            |> List.foldl addOrRemoveAcc ( model, [] )
            |> (\( newModel, eff ) ->
                    ( newModel
                    , txIds
                        |> List.filter (flip Dict.member newModel.network.txs >> not)
                        |> List.length
                        |> notify "Removed-transactions"
                        |> (++) eff
                    )
               )

    else
        let
            toAdd =
                txIds
                    |> List.filter (flip Dict.member model.network.txs >> not)
        in
        toAdd
            |> List.foldl addOrRemoveAcc
                ( model
                , List.length toAdd
                    |> notify "Added-transactions"
                )


setTracingMode : TracingMode -> Model -> ( Model, List Effect )
setTracingMode tm model =
    s_tracingMode tm model.config
        |> flip s_config model
        |> n


updateRelationDetails : Update.Config -> ( Id, Id ) -> RelationDetails.Msg -> Model -> ( Model, List Effect )
updateRelationDetails uc id msg model =
    getRelationDetails model id
        |> Maybe.map
            (\rdModel ->
                let
                    ( nVs, eff ) =
                        RelationDetails.update uc id msg rdModel
                in
                ( { model | details = Just (RelationDetails id nVs) }, eff )
            )
        |> Maybe.withDefault (n model)


getRelationDetails : Model -> ( Id, Id ) -> Maybe RelationDetails.Model
getRelationDetails model id =
    case model.details of
        Just (RelationDetails rId rdModel) ->
            if rId /= id then
                Nothing

            else
                Just rdModel

        _ ->
            Nothing


fetchEgonet : Id -> Bool -> Api.Data.Address -> Model -> ( Model, List Effect )
fetchEgonet id autoLinkInTraceMode data model =
    -- networks without the relations capability have no precomputed
    -- relations: even the pair-edge lookups against visible addresses can
    -- take tens of seconds on busy addresses, so skip edge discovery
    -- entirely (edges appear only from expanded transactions)
    if supports NetworkCapabilities.Relations (Id.network id) model then
        fetchEgonetUnlimited id autoLinkInTraceMode data model

    else
        n model


fetchEgonetUnlimited : Id -> Bool -> Api.Data.Address -> Model -> ( Model, List Effect )
fetchEgonetUnlimited id autoLinkInTraceMode data model =
    let
        ( outOnlyIds, incOnlyIds ) =
            model.network.addresses
                |> Dict.keys
                |> List.foldl
                    (\aId ( out, inc ) ->
                        if (aId == id) || (Id.network aId /= Id.network id) then
                            ( out, inc )

                        else
                            case Network.aggEdgeNeedsData id aId model.network of
                                ( True, True ) ->
                                    ( aId :: out
                                    , aId :: inc
                                    )

                                ( True, False ) ->
                                    ( aId :: out
                                    , inc
                                    )

                                ( False, True ) ->
                                    ( out
                                    , aId :: inc
                                    )

                                ( False, False ) ->
                                    ( out
                                    , inc
                                    )
                    )
                    ( [], [] )
    in
    if List.isEmpty outOnlyIds && List.isEmpty incOnlyIds then
        n model

    else
        let
            nw =
                incOnlyIds
                    |> List.foldl
                        (\nid ->
                            Network.updateAggEdge
                                (AggEdge.initId id nid)
                                (AggEdge.setLoading Incoming id)
                                >> Network.insertFetchedEdge Incoming id nid
                        )
                        model.network

            nw2 =
                outOnlyIds
                    |> List.foldl
                        (\nid ->
                            Network.updateAggEdge
                                (AggEdge.initId id nid)
                                (AggEdge.setLoading Outgoing id)
                                >> Network.insertFetchedEdge Outgoing id nid
                        )
                        nw
        in
        ( CheckingNeighbors.initAddress data outOnlyIds incOnlyIds model.checkingNeighbors
            |> flip s_checkingNeighbors model
            |> s_network nw2
        , getRelations id Outgoing autoLinkInTraceMode outOnlyIds
            ++ getRelations id Incoming autoLinkInTraceMode incOnlyIds
        )


getRelations : Id -> Direction -> Bool -> List Id -> List Effect
getRelations id dir autoLinkInTraceMode onlyIds =
    if List.isEmpty onlyIds then
        []

    else
        BrowserGotRelationsToVisibleNeighbors { id = id, dir = dir, requestIds = onlyIds, autoLinkInTraceMode = autoLinkInTraceMode }
            |> Api.GetAddressNeighborsEffect
                { currency = Id.network id
                , address = Id.id id
                , isOutgoing = dir == Outgoing
                , onlyIds =
                    onlyIds
                        |> List.map Id.id
                        |> Just
                , includeLabels = False
                , includeActors = False
                , pagesize = List.length onlyIds
                , nextpage = Nothing
                }
            |> ApiEffect
            |> List.singleton


handleTx : Update.Config -> { a | direction : Direction, addressId : Id } -> Maybe Id -> Api.Data.Tx -> Model -> ( Model, List Effect )
handleTx uc config neighborId tx model =
    case neighborId of
        Just nid ->
            let
                newModel =
                    CheckingNeighbors.remove nid config.addressId model.checkingNeighbors
                        |> flip s_checkingNeighbors model
            in
            if GTx.hasAddress config.direction (Id.id nid) tx then
                addTx uc config.addressId config.direction (Just nid) tx newModel

            else
                placeNeighborIfError uc config nid model

        Nothing ->
            let
                hasIncomingAnchorAdjacency =
                    GTx.hasAddress Incoming (Id.id config.addressId) tx

                hasOutgoingAnchorAdjacency =
                    GTx.hasAddress Outgoing (Id.id config.addressId) tx
            in
            if
                hasIncomingAnchorAdjacency
                    || hasOutgoingAnchorAdjacency
            then
                addTx uc config.addressId config.direction Nothing tx model

            else
                ( model
                    |> s_network (Network.updateAddress config.addressId (Txs Set.empty |> txsSetter config.direction) model.network)
                , NoAdjaccentTxForAddressFound config.addressId
                    |> InfoError
                    |> ErrorEffect
                    |> List.singleton
                )


placeNeighborIfError : Update.Config -> { a | direction : Direction, addressId : Id } -> Id -> Model -> ( Model, List Effect )
placeNeighborIfError uc config nid model =
    let
        newModel =
            CheckingNeighbors.remove nid config.addressId model.checkingNeighbors
                |> flip s_checkingNeighbors model
    in
    if CheckingNeighbors.isEmpty nid newModel.checkingNeighbors then
        CheckingNeighbors.getData nid model.checkingNeighbors
            |> Maybe.map
                (\data ->
                    browserGotAddressData uc nid (NextTo ( config.direction, config.addressId )) data newModel
                        |> mapSecond
                            ((::)
                                (NoAdjacentTxForAddressAndNeighborFound config.addressId nid
                                    |> InfoError
                                    |> ErrorEffect
                                )
                            )
                )
            |> Maybe.withDefault (n newModel)

    else
        n newModel


handleWorkflowNextUtxo : Update.Config -> WorkflowNextUtxoTx.Config -> Maybe Id -> WorkflowNextUtxoTx.Workflow -> Model -> ( Model, List Effect )
handleWorkflowNextUtxo uc config neighborId wf model =
    case wf of
        Workflow.Ok { tx, skippedCount, skippedHashes } ->
            let
                ( newModel, eff ) =
                    Api.Data.TxTxUtxo tx
                        |> flip (handleTx uc config neighborId) model

                txId =
                    Id.init tx.currency tx.txHash

                -- The workflow direction's TxsLoading needs to be cleared even
                -- when the per-address propagation in Network.addTxWithPosition
                -- doesn't touch it (e.g. self-loop txs where Init.Pathfinder.Tx
                -- filters the anchor out of `outputs` because it's in `inputs`,
                -- so backward navigation ending on a peeling tx never updates
                -- incomingTxs). Insert the result tx into the workflow-direction
                -- tx-set explicitly; idempotent if it's already there.
                modelWithLoadingCleared =
                    newModel
                        |> s_network
                            (Network.updateAddress config.addressId
                                (\addr ->
                                    case config.direction of
                                        Incoming ->
                                            { addr | incomingTxs = PathfinderAddress.txsInsertId txId addr.incomingTxs }

                                        Outgoing ->
                                            { addr | outgoingTxs = PathfinderAddress.txsInsertId txId addr.outgoingTxs }
                                )
                                newModel.network
                            )

                extraEff =
                    if skippedCount > 0 then
                        if skippedCount < 3 then
                            [ StatusbarLogEffect
                                "Auto-extended through {0} skipped change/self transaction(s) ({1}) for address {2}"
                                [ String.fromInt skippedCount
                                , String.join ", " skippedHashes
                                , Id.id config.addressId
                                ]
                            ]

                        else
                            [ StatusbarLogEffect
                                "Auto-extended through {0} skipped change/self transaction(s) for address {1}"
                                [ String.fromInt skippedCount
                                , Id.id config.addressId
                                ]
                            ]

                    else
                        []
            in
            ( modelWithLoadingCleared, eff ++ extraEff )

        Workflow.Next eff ->
            eff
                |> List.map (Api.map (WorkflowNextUtxoTx config neighborId))
                |> List.map ApiEffect
                |> pair model

        Workflow.Err err ->
            case neighborId of
                Just nid ->
                    placeNeighborIfError uc config nid model

                Nothing ->
                    case err of
                        WorkflowNextUtxoTx.NoTxFound ->
                            ( model
                                |> s_network (Network.updateAddress config.addressId (Txs Set.empty |> txsSetter config.direction) model.network)
                            , NoAdjaccentTxForAddressFound config.addressId
                                |> InfoError
                                |> ErrorEffect
                                |> List.singleton
                            )

                        WorkflowNextUtxoTx.MaxChangeHopsLimit maxHops lastTx ->
                            ( model
                                |> s_network
                                    (Network.updateAddress config.addressId (TxsLastCheckedChangeTx lastTx |> txsSetter config.direction) model.network)
                            , [ StatusbarLogEffect
                                    "Auto-extension hit the {0}-hop limit for address {1}. Click again to continue from the last checked change/self transaction."
                                    [ String.fromInt maxHops
                                    , Id.id config.addressId
                                    ]
                              , MaxChangeHopsLimitReached maxHops config.addressId
                                    |> InfoError
                                    |> ErrorEffect
                              ]
                            )


handleWorkflowNextTxByTime : Update.Config -> WorkflowNextTxByTime.Config -> Maybe Id -> WorkflowNextTxByTime.Workflow -> Model -> ( Model, List Effect )
handleWorkflowNextTxByTime uc config neighborId wf model =
    case wf of
        Workflow.Ok tx ->
            handleTx uc config neighborId tx model

        Workflow.Next eff ->
            eff
                |> List.map (Api.map (WorkflowNextTxByTime config neighborId))
                |> List.map ApiEffect
                |> pair model

        Workflow.Err WorkflowNextTxByTime.NoTxFound ->
            case neighborId of
                Just nid ->
                    placeNeighborIfError uc config nid model

                Nothing ->
                    ( model
                        |> s_network (Network.updateAddress config.addressId (Txs Set.empty |> txsSetter config.direction) model.network)
                    , NoAdjaccentTxForAddressFound config.addressId
                        |> InfoError
                        |> ErrorEffect
                        |> List.singleton
                    )


browserGotAddressData : Update.Config -> Id -> FindPosition -> Api.Data.Address -> Model -> ( Model, List Effect )
browserGotAddressData uc providedId position data model =
    let
        id =
            providedId |> Tuple.mapSecond (Data.normalizeIdentifier (Id.network providedId))

        clusterId =
            Id.initClusterIdFromAddress data

        isSecondAddressFromSameCluster =
            Network.isClusterFriendAlreadyOnGraph clusterId
                model.network
                && not (Network.hasLoadedAddress id model.network)

        ncolors =
            if isSecondAddressFromSameCluster then
                Colors.assignNextColor Colors.Clusters clusterId model.colors

            else
                model.colors

        clusterColor =
            Colors.getAssignedColor Colors.Clusters clusterId ncolors
                |> Maybe.map .color

        ( newAddress, net ) =
            Network.addAddressWithPosition model.config position id model.network
                |> mapSecond (Network.updateAddress id (s_data (Success data)))
                |> mapSecond (Network.updateAddressesByClusterId clusterId (s_clusterColor clusterColor))

        ( clusters, effCluster ) =
            if Dict.member clusterId model.clusters || Data.isAccountLike data.currency then
                ( model.clusters, [] )

            else
                ( Dict.insert clusterId RemoteData.Loading model.clusters
                  -- Api.Data.Cluster has no freshClusterId field, so normalize the
                  -- response's .cluster to the id the request was made with
                  -- (the fresh-aware Data.addressCluster). This keeps the clusters
                  -- dict key, plugin messages, the cluster info panel and follow-up
                  -- entity requests in the same id space, regardless of which id
                  -- the backend echoes back.
                , [ (\cluster -> { cluster | cluster = Data.addressCluster data } |> BrowserGotClusterData clusterId)
                        |> Api.GetEntityEffectWithDetails
                            { currency = Id.network id
                            , entity = Data.addressCluster data
                            , includeActors = False
                            , includeBestTag = False
                            }
                        |> ApiEffect
                  ]
                )

        -- Pre-fetch the next transaction in both directions right after the
        -- address data arrives, so a later expand click resolves without an
        -- API round-trip (user decision 2026-08-31). Results are parked in
        -- TxsPrefetched via the *Prefetch workflow messages; a reloaded
        -- address (already on the graph with data) is not prefetched again.
        -- Lite networks only: their cold listings take seconds, while on
        -- core networks the listing is fast and the prefetch mostly spends
        -- the user's request quota on addresses nobody expands.
        prefetchEff =
            if Network.hasLoadedAddress id model.network || not (isLiteNetwork (Id.network id) model) then
                []

            else
                prefetchNextTxEffects net id data

        transform =
            case position of
                AtViewportCenter _ _ ->
                    -- Don't move the viewport when adding at viewport center
                    model.transform

                _ ->
                    (uc.size
                        |> Maybe.map
                            (\{ width, height } ->
                                { width = width
                                , height = height
                                }
                            )
                        |> Maybe.map Transform.politeMove
                        |> Maybe.withDefault Transform.move
                    )
                        { x = newAddress.x * unit

                        -- Pan horizontally only: keep the current vertical
                        -- position so auto-expand doesn't jump up/down.
                        , y = Transform.getCurrent model.transform |> .y
                        , z = Transform.initZ
                        }
                        model.transform
    in
    model
        |> s_network net
        |> s_transform transform
        |> updateTagDataOnAddress id
        --|> s_details details
        |> s_colors ncolors
        |> s_clusters clusters
        |> pairTo
            (fetchTagSummaryForId True model.tagSummaries id
                :: fetchActorsForAddress data model.actors
                --++ eff
                ++ effCluster
                ++ [ fetchAddressPubkeyRelations id Nothing
                   , InternalEffect (InternalPathfinderAddedAddress newAddress.id)
                   ]
                ++ prefetchEff
            )
        |> and (checkSelection uc)


fetchAddressPubkeyRelations : Id -> Maybe String -> Effect
fetchAddressPubkeyRelations id nextpage =
    BrowserGotAddressPubkeyRelations id
        |> Api.ListRelatedAddressesEffect
            { currency = Id.network id
            , address = Id.id id
            , reltype = Api.Request.Addresses.AddressRelationTypePubkey
            , pagesize = relatedAddressesPageSize
            , nextpage = nextpage
            }
        |> ApiEffect


updateAddressRelatedData : Id -> Api.Data.RelatedAddresses -> Model -> Model
updateAddressRelatedData id x model =
    { model
        | network =
            Network.updateAddress id
                (\address ->
                    let
                        withRelatedAddresses =
                            x.relatedAddresses
                                |> List.foldl
                                    (\related acc ->
                                        Dict.update related.currency
                                            (Maybe.map (Set.insert related.address)
                                                >> Maybe.withDefault (Set.singleton related.address)
                                                >> Just
                                            )
                                            acc
                                    )
                                    address.networks

                        withCurrentAddress =
                            Dict.update (Id.network id)
                                (Maybe.map (Set.insert (Id.id id))
                                    >> Maybe.withDefault (Set.singleton (Id.id id))
                                    >> Just
                                )
                                withRelatedAddresses
                    in
                    { address
                        | networks = withCurrentAddress
                    }
                )
                model.network
    }


userClickedAddressCheckboxInTable : FindPosition -> Id -> Model -> ( Model, List Effect )
userClickedAddressCheckboxInTable position id model =
    if Dict.member id model.network.addresses then
        removeAddress id model

    else
        loadAddressWithPosition True position id model


userClickedAggEdgeCheckboxInTable : Direction -> Id -> Api.Data.NeighborAddress -> Model -> ( Model, List Effect )
userClickedAggEdgeCheckboxInTable dir anchorId data model =
    -- the pair request below needs the neighbors endpoint; the table is hidden
    -- where the backend has no relations, this guards leftover paths
    if not (supports NetworkCapabilities.Relations (Id.network anchorId) model) then
        n model

    else
        let
            id =
                Id.init data.address.currency data.address.address

            flippedDir =
                Direction.flip dir

            aggEdgeId =
                AggEdge.initId id anchorId
        in
        if Network.hasAddress id model.network then
            if Network.hasAggEdge aggEdgeId model.network then
                removeAggEdge aggEdgeId model
                    |> and
                        (\newModel ->
                            if Dict.member id newModel.network.addressAggEdgeMap then
                                n newModel

                            else
                                removeAddress id newModel
                        )

            else
                ( model.network
                    |> Network.upsertAggEdgeData model.config anchorId dir data
                    |> flip s_network model
                , BrowserGotRelationsToVisibleNeighbors { id = anchorId, dir = flippedDir, requestIds = [ id ], autoLinkInTraceMode = True }
                    |> Api.GetAddressNeighborsEffect
                        { currency = Id.network anchorId
                        , address = Id.id anchorId
                        , isOutgoing = flippedDir == Outgoing
                        , onlyIds = Just [ data.address.address ]
                        , includeLabels = False
                        , includeActors = False
                        , pagesize = 1
                        , nextpage = Nothing
                        }
                    |> ApiEffect
                    |> List.singleton
                )

        else
            loadAddressWithPosition True (NextTo ( dir, anchorId )) id model


userClickedTx : Update.Config -> Id -> Model -> ( Model, List Effect )
userClickedTx uc id model =
    if addsToSelection model || model.pointerTool == Select then
        let
            modelS =
                toggleMultiSelect model (MSelectedTx id)
        in
        n { modelS | details = Nothing }

    else if not (Update.networkServed uc (Id.network id)) then
        -- switched-off network (see UserClickedAddress): select in place, and
        -- skip the tag lookup selectTx would fire — that request would 403 too
        case Dict.get id model.network.txs of
            Just _ ->
                let
                    ( m1, eff ) =
                        unselect model
                in
                Network.updateTx id (s_selected True) m1.network
                    |> flip s_network m1
                    |> s_selection (SelectedTx id)
                    |> pairTo eff

            Nothing ->
                n model

    else
        ( model
        , Route.txRoute
            { network = Id.network id
            , txHash = Id.id id
            }
            |> NavPushRouteEffect
            |> List.singleton
        )


fitGraph : Update.Config -> Model -> Model
fitGraph uc model =
    { model
        | transform =
            uc.size
                |> Maybe.map
                    (\{ width, height } ->
                        { width = width - searchBoxMinWidth / 2
                        , height = height
                        }
                    )
                |> Maybe.map
                    (\viewport ->
                        Network.getBoundingBox model.network
                            |> bboxWithUnit
                            |> addMarginPathfinder
                            |> flip (Transform.updateByBoundingBox viewport) model.transform
                    )
                |> Maybe.withDefault model.transform
    }


expandAddress : Update.Config -> Address -> Direction -> Model -> ( Model, List Effect )
expandAddress uc address direction model =
    let
        id =
            address.id

        ( newmodel, eff ) =
            model
                |> selectAddress id

        setter =
            txsSetter direction

        setLoading =
            s_network
                (Network.updateAddress id (setter TxsLoading) newmodel.network)
    in
    case getTxs address direction of
        Txs _ ->
            n newmodel

        TxsPrefetched tx ->
            applyPrefetchedTx uc { addressId = id, direction = direction } tx newmodel

        TxsLoading ->
            n newmodel

        TxsLastCheckedChangeTx tx ->
            ( newmodel
                |> setLoading
            , let
                config =
                    { addressId = id
                    , direction = direction
                    , indexSelection = WorkflowNextUtxoTx.BiggestByValue
                    }
              in
              WorkflowNextUtxoTx.start config tx
                |> Workflow.mapEffect (WorkflowNextUtxoTx config Nothing)
                |> Workflow.next
                |> List.map ApiEffect
            )

        TxsNotFetched ->
            ( newmodel |> setLoading
            , Nothing
                |> getNextTxEffects newmodel.network id direction { addBetweenLinks = False, addAnyLinks = True }
                |> (++) eff
            )


deleteSelection : Model -> ( Model, List Effect )
deleteSelection model =
    (case model.selection of
        SelectedConversionEdge ( _, _ ) ->
            n model

        SelectedAddress id ->
            removeAddress id model

        SelectedTx id ->
            removeTx id model

        MultiSelect items ->
            List.foldl
                (\i ( m, _ ) ->
                    case i of
                        MSelectedAddress id ->
                            removeAddress id m

                        MSelectedTx id ->
                            removeTx id m
                )
                ( model, [] )
                items

        SelectedAggEdge id ->
            removeAggEdge id model

        WillSelectTx _ ->
            n model

        WillSelectAddress _ ->
            n model

        WillSelectAggEdge _ ->
            n model

        NoSelection ->
            n model
    )
        |> and unselect


updateTagDataOnAddress : Id -> Model -> Model
updateTagDataOnAddress addressId m =
    let
        tag =
            Dict.get addressId m.tagSummaries

        cluster =
            Dict.get addressId m.network.addresses
                |> Maybe.andThen Address.getClusterId
                |> Maybe.andThen (flip Dict.get m.clusters)
                |> Maybe.andThen RemoteData.toMaybe

        updateTagsummaryData clusterOnly tagdata =
            let
                actorlabel =
                    case tagdata.bestActor of
                        Just actor ->
                            Dict.get actor m.actors
                                |> Maybe.map .label
                                |> Maybe.Extra.orElse tagdata.bestLabel

                        _ ->
                            Nothing
            in
            (if TagSummary.isExchangeNode tagdata then
                Network.updateAddress addressId
                    (s_exchange tagdata.bestLabel)
                    m.network

             else
                m.network
            )
                |> Network.updateAddress addressId (s_hasTags (tagdata.tagCount > 0 && not (TagSummary.hasOnlyExchangeTags tagdata) && not clusterOnly))
                |> Network.updateAddress addressId
                    (\t ->
                        { t
                            | hasClusterTagsOnly = clusterOnly && not (TagSummary.hasOnlyExchangeTags tagdata)
                            , listTag = ListTag.fromTagSummary tagdata
                        }
                    )
                |> Network.updateAddress addressId (s_actor actorlabel)
                |> Network.updateAddress addressId
                    (\addr ->
                        { addr | addressServiceType = getAddressType addr cluster }
                    )

        net td =
            case td of
                HasTagSummaries { withCluster } ->
                    updateTagsummaryData False withCluster

                HasTagSummaryWithCluster ts ->
                    updateTagsummaryData False ts

                HasTagSummaryOnlyWithCluster ts ->
                    updateTagsummaryData True ts

                HasTagSummaryWithoutCluster ts ->
                    updateTagsummaryData False ts

                HasExchangeTagOnly ->
                    m.network
                        |> Network.updateAddress addressId (s_hasTags False)
                        |> Network.updateAddress addressId (\t -> { t | hasClusterTagsOnly = False, listTag = Nothing })

                HasClusterTagsOnlyButNoDirect ->
                    m.network
                        |> Network.updateAddress addressId (s_hasTags False)
                        |> Network.updateAddress addressId (\t -> { t | hasClusterTagsOnly = True, listTag = Nothing })

                HasTags _ ->
                    m.network
                        |> Network.updateAddress addressId (s_hasTags False)
                        |> Network.updateAddress addressId (\t -> { t | hasClusterTagsOnly = False, listTag = Nothing })

                _ ->
                    m.network
                        |> Network.updateAddress addressId (s_hasTags False)
                        |> Network.updateAddress addressId (\t -> { t | hasClusterTagsOnly = False, listTag = Nothing })

        -- only when the address has tags of its own: a cluster is
        -- heuristic, and cluster tags alone must not disable tracing on an
        -- address the cluster's owner may not even control. With direct
        -- tags, the summary that also folds in the best cluster tag (the
        -- default fetch) is fine.
        addressLevelSummary td =
            case td of
                HasTagSummaries { withoutCluster } ->
                    Just withoutCluster

                HasTagSummaryWithoutCluster ts ->
                    Just ts

                HasTagSummaryWithCluster ts ->
                    Just ts

                _ ->
                    Nothing

        withServiceStop td =
            Network.updateAddress addressId
                (\addr -> { addr | serviceStop = addressLevelSummary td |> Maybe.andThen TagSummary.expandStopConcept })
    in
    tag |> Maybe.map (\td -> { m | network = net td |> withServiceStop td }) |> Maybe.withDefault m


getNextTxEffects : Network -> Id -> Direction -> { addBetweenLinks : Bool, addAnyLinks : Bool } -> Maybe Id -> List Effect
getNextTxEffects network addressId direction { addBetweenLinks, addAnyLinks } neighborId =
    Network.getRecentTxForAddress network (Direction.flip direction) addressId
        |> Maybe.map
            (\tx ->
                if addAnyLinks then
                    case tx.type_ of
                        Tx.Account t ->
                            let
                                config =
                                    { addressId = addressId
                                    , direction = direction
                                    }
                            in
                            WorkflowNextTxByTime.startByHeight config t.raw.height t.raw.currency
                                |> Workflow.mapEffect (WorkflowNextTxByTime config neighborId)
                                |> Workflow.next
                                |> List.map ApiEffect

                        Tx.Utxo t ->
                            let
                                config =
                                    { addressId = addressId
                                    , direction = direction
                                    , indexSelection = WorkflowNextUtxoTx.BiggestByValue
                                    }
                            in
                            WorkflowNextUtxoTx.start config t.raw
                                |> Workflow.mapEffect (WorkflowNextUtxoTx config neighborId)
                                |> Workflow.next
                                |> List.map ApiEffect

                else
                    []
            )
        |> Maybe.Extra.withDefaultLazy
            (\_ ->
                let
                    config =
                        { addressId = addressId
                        , direction = direction
                        }
                in
                if addBetweenLinks then
                    neighborId
                        |> Maybe.map (WorkflowNextTxByTime.startBetween config)
                        |> Maybe.withDefault (WorkflowNextTxByTime.start config)
                        |> Workflow.mapEffect (WorkflowNextTxByTime config neighborId)
                        |> Workflow.next
                        |> List.map ApiEffect

                else if addAnyLinks then
                    WorkflowNextTxByTime.start config
                        |> Workflow.mapEffect (WorkflowNextTxByTime config neighborId)
                        |> Workflow.next
                        |> List.map ApiEffect

                else
                    []
            )


{-| Consume a prefetched next-tx on expand click: insert it into the graph the
same way the live workflow's `Workflow.Ok` would, minus the skip statusbar
logs (any change-hop skipping already happened silently at prefetch time).
-}
applyPrefetchedTx : Update.Config -> { addressId : Id, direction : Direction } -> Api.Data.Tx -> Model -> ( Model, List Effect )
applyPrefetchedTx uc config tx model =
    let
        ( newModel, eff ) =
            handleTx uc config Nothing tx model

        -- mirror handleWorkflowNextUtxo's explicit tx-set insert: addTx's
        -- per-address propagation misses the workflow direction on self-loop
        -- txs, which would leave the expand handle stuck
        modelWithLoadingCleared =
            case tx of
                Api.Data.TxTxUtxo t ->
                    newModel
                        |> s_network
                            (Network.updateAddress config.addressId
                                (\addr ->
                                    case config.direction of
                                        Incoming ->
                                            { addr | incomingTxs = PathfinderAddress.txsInsertId (Id.init t.currency t.txHash) addr.incomingTxs }

                                        Outgoing ->
                                            { addr | outgoingTxs = PathfinderAddress.txsInsertId (Id.init t.currency t.txHash) addr.outgoingTxs }
                                )
                                newModel.network
                            )

                Api.Data.TxTxAccount _ ->
                    newModel
    in
    ( modelWithLoadingCleared, eff )


{-| Park a background prefetch result on the address — but only while the
direction is still untouched: a click may have started the live workflow
(TxsLoading) or even landed a tx (Txs \_) in the meantime, and the prefetch
must never clobber that.
-}
storePrefetchResult : { a | addressId : Id, direction : Direction } -> Txs -> Model -> Model
storePrefetchResult config txsState model =
    model
        |> s_network
            (Network.updateAddress config.addressId
                (\addr ->
                    if getTxs addr config.direction == TxsNotFetched then
                        txsSetter config.direction txsState addr

                    else
                        addr
                )
                model.network
            )


handlePrefetchWorkflowNextUtxo : WorkflowNextUtxoTx.Config -> WorkflowNextUtxoTx.Workflow -> Model -> ( Model, List Effect )
handlePrefetchWorkflowNextUtxo config wf model =
    case wf of
        Workflow.Ok { tx } ->
            storePrefetchResult config (TxsPrefetched (Api.Data.TxTxUtxo tx)) model
                |> n

        Workflow.Next eff ->
            eff
                |> List.map (Api.map (WorkflowNextUtxoTxPrefetch config))
                |> List.map ApiEffect
                |> pair model

        Workflow.Err (WorkflowNextUtxoTx.MaxChangeHopsLimit _ lastTx) ->
            storePrefetchResult config (TxsLastCheckedChangeTx lastTx) model
                |> n

        Workflow.Err WorkflowNextUtxoTx.NoTxFound ->
            -- deliberately NOT stored: a later expand click re-runs the live
            -- workflow and surfaces the "no adjacent tx" toast exactly as
            -- before prefetching existed
            n model


handlePrefetchWorkflowNextTxByTime : WorkflowNextTxByTime.Config -> WorkflowNextTxByTime.Workflow -> Model -> ( Model, List Effect )
handlePrefetchWorkflowNextTxByTime config wf model =
    case wf of
        Workflow.Ok tx ->
            ( storePrefetchResult config (TxsPrefetched tx) model
            , prefetchCounterpartyEffects config tx model
            )

        Workflow.Next eff ->
            eff
                |> List.map (Api.map (WorkflowNextTxByTimePrefetch config))
                |> List.map ApiEffect
                |> pair model

        Workflow.Err WorkflowNextTxByTime.NoTxFound ->
            n model


{-| Background-fetch the address on the far side of a freshly prefetched
next-tx (user decision 2026-08-31): placing that address after an expand click
is the remaining round-trip, and on external-backend networks it is the most
expensive one. Account txs only — a UTXO tx has no single counterparty (the
user picks one from the io lists). One hop, no recursion: a stored address
does not prefetch anything further until it is actually placed on the graph.
-}
prefetchCounterpartyEffects : { a | addressId : Id, direction : Direction } -> Api.Data.Tx -> Model -> List Effect
prefetchCounterpartyEffects config tx model =
    case tx of
        Api.Data.TxTxAccount t ->
            let
                cid =
                    Id.init t.network
                        (case config.direction of
                            Incoming ->
                                t.fromAddress

                            Outgoing ->
                                t.toAddress
                        )
            in
            if Network.hasAddress cid model.network || Dict.member cid model.prefetchedAddresses || cid == config.addressId then
                []

            else
                [ BrowserGotPrefetchedAddressData cid
                    |> Api.GetAddressEffect
                        { currency = Id.network cid
                        , address = Id.id cid
                        , includeActors = True
                        }
                    |> ApiEffect
                ]

        Api.Data.TxTxUtxo _ ->
            []


{-| The background twin of `getNextTxEffects` (addAnyLinks semantics, no
neighbor anchoring): same workflow entry points, but results are routed to the
\*Prefetch messages, which park the tx instead of inserting it.

A direction whose tx count is 0 is skipped outright — the expand handle is not
even rendered there (the view's `nonZero` rule), and on external-backend
networks the doomed pagesize-1 listing would scan the whole history looking
for a row that does not exist (2026-08-31, the spam-token-only address case).

-}
prefetchNextTxEffects : Network -> Id -> Api.Data.Address -> List Effect
prefetchNextTxEffects network addressId data =
    [ ( Incoming, data.noIncomingTxs ), ( Outgoing, data.noOutgoingTxs ) ]
        |> List.filter (\( _, count ) -> count > 0)
        |> List.map Tuple.first
        |> List.concatMap
            (\direction ->
                Network.getRecentTxForAddress network (Direction.flip direction) addressId
                    |> Maybe.map
                        (\tx ->
                            case tx.type_ of
                                Tx.Account t ->
                                    let
                                        config =
                                            { addressId = addressId
                                            , direction = direction
                                            }
                                    in
                                    WorkflowNextTxByTime.startByHeight config t.raw.height t.raw.currency
                                        |> Workflow.mapEffect (WorkflowNextTxByTimePrefetch config)
                                        |> Workflow.next
                                        |> List.map ApiEffect

                                Tx.Utxo t ->
                                    let
                                        config =
                                            { addressId = addressId
                                            , direction = direction
                                            , indexSelection = WorkflowNextUtxoTx.BiggestByValue
                                            }
                                    in
                                    WorkflowNextUtxoTx.start config t.raw
                                        |> Workflow.mapEffect (WorkflowNextUtxoTxPrefetch config)
                                        |> Workflow.next
                                        |> List.map ApiEffect
                        )
                    |> Maybe.Extra.withDefaultLazy
                        (\_ ->
                            let
                                config =
                                    { addressId = addressId
                                    , direction = direction
                                    }
                            in
                            WorkflowNextTxByTime.start config
                                |> Workflow.mapEffect (WorkflowNextTxByTimePrefetch config)
                                |> Workflow.next
                                |> List.map ApiEffect
                        )
            )


updateByRoute : Update.Config -> Route -> Model -> ( Model, List Effect )
updateByRoute uc route model =
    let
        pathfinderReady =
            uc.size /= Nothing
    in
    if not pathfinderReady then
        ( model
        , [ PostponeUpdateByRouteEffect route
          ]
        )

    else if model.route == route then
        n model

    else
        model
            |> s_route route
            |> (if route == Route.Root then
                    n

                else
                    forcePushHistory
               )
            |> and (updateByRoute_ uc route)
            |> and (syncSidePanel uc)


addPathsToGraph : Update.Config -> Model -> String -> { x | outgoing : Bool, autolinkInTraceMode : Bool } -> List (List PathHopType) -> ( Model, List Effect )
addPathsToGraph uc model net config listOfPaths =
    let
        baseModelUnselected =
            unselect model
    in
    List.foldl
        (\paths ( m, eff ) ->
            addPathToGraph uc m net config paths
                |> Tuple.mapSecond ((++) eff)
        )
        baseModelUnselected
        listOfPaths


addPathToGraph : Update.Config -> Model -> String -> { x | outgoing : Bool, autolinkInTraceMode : Bool } -> List PathHopType -> ( Model, List Effect )
addPathToGraph uc model net config list =
    let
        getAddress adr =
            case adr of
                Route.AddressHop _ a ->
                    Just (Data.normalizeIdentifier net a)

                _ ->
                    Nothing

        pathTypeToAddressId pt =
            case pt of
                AddressHop _ x ->
                    Just (Id.init net (Data.normalizeIdentifier net x))

                _ ->
                    Nothing

        pathTypeToSelection pt =
            case pt of
                AddressHop _ x ->
                    MSelectedAddress (Id.init net (Data.normalizeIdentifier net x))

                TxHop txh ->
                    MSelectedTx (Id.init net (Data.normalizeTxIdentifier net txh))

        startAddressCoords =
            list
                |> List.head
                |> Maybe.andThen pathTypeToAddressId
                |> Maybe.andThen (flip Network.getAddressCoords model.network)

        newSelections =
            list |> List.map pathTypeToSelection

        startCoordsPrel =
            startAddressCoords
                |> Maybe.withDefault { x = 0, y = 0 }

        startY =
            Network.getYForPathFromX model.network { isOutgoing = config.outgoing } startCoordsPrel.x startCoordsPrel.y

        startCoords =
            startCoordsPrel |> s_y (max startY startCoordsPrel.y)

        startAddressOnGraphAlready =
            startAddressCoords /= Nothing

        isDuplicateAddress i =
            Maybe.andThen
                (\adr ->
                    list
                        |> List.take i
                        |> List.Extra.find (getAddress >> (==) (Just adr))
                )
                >> (/=) Nothing

        addressCount =
            list
                |> List.filterMap getAddress
                |> List.foldl
                    (\a -> Dict.update a (Maybe.map ((+) 1) >> Maybe.withDefault 0 >> Just))
                    Dict.empty

        accf ( i, a ) { m, eff, x, y, previousAddress } =
            let
                address =
                    getAddress a

                prevCount =
                    previousAddress
                        |> Maybe.andThen (flip Dict.get addressCount)
                        |> Maybe.withDefault 0

                ( xOffset, yOffset ) =
                    if isDuplicateAddress (i - 1) previousAddress && prevCount > 0 then
                        ( 0, 0 )

                    else if isDuplicateAddress i address then
                        ( 0, 0 )

                    else
                        ( if startAddressOnGraphAlready && i == 0 then
                            0

                          else
                            nodeXOffset
                                * (if config.outgoing then
                                    1

                                   else
                                    -1
                                  )
                        , 0
                        )

                x_ =
                    x + xOffset

                y_ =
                    y + yOffset

                action =
                    case a of
                        Route.AddressHop _ adr ->
                            loadAddressWithPosition config.autolinkInTraceMode (Fixed x_ y_) ( net, Data.normalizeIdentifier net adr )

                        Route.TxHop h ->
                            loadTxWithPosition (Fixed x_ y_) config.autolinkInTraceMode False ( net, Data.normalizeTxIdentifier net h )

                annotations =
                    case a of
                        Route.AddressHop SourceAddress adr ->
                            Annotations.set
                                ( net, Data.normalizeIdentifier net adr )
                                (Locale.string uc.locale "source address")
                                (Just Colors.annotation1_color)
                                m.annotations

                        Route.AddressHop DestinationAddress adr ->
                            Annotations.set
                                ( net, Data.normalizeIdentifier net adr )
                                (Locale.string uc.locale "destination address")
                                (Just Colors.annotation2_color)
                                m.annotations

                        _ ->
                            m.annotations

                ( nm, effn ) =
                    m |> s_annotations annotations |> action
            in
            { m = nm
            , eff = eff ++ effn
            , x = x_
            , y = y_
            , previousAddress = address
            }

        result =
            list
                |> List.indexedMap pair
                |> List.foldl accf
                    { m = model
                    , eff = []
                    , x = startCoords.x
                    , y = startCoords.y
                    , previousAddress = Nothing
                    }
    in
    ( result.m |> (\m -> multiSelect m newSelections True) |> fitGraph uc, result.eff )


updateByRoute_ : Update.Config -> Route -> Model -> ( Model, List Effect )
updateByRoute_ uc route model =
    let
        -- Compute viewport center in graph coordinates for placing new nodes
        viewportCenter =
            Transform.getCurrent model.transform
                |> (\t -> AtViewportCenter (t.x / unit) (t.y / unit))
    in
    case route |> Log.log "route" of
        Route.Root ->
            unselect model

        -- deep-link identifiers are normalized like every other entry path
        -- (lowercase hex on EVM networks): nodes are keyed by the API's
        -- lowercased ids, so a checksummed address in the URL would load the
        -- node but never select it (panel stays closed)
        Route.Network network (Route.Address a _) ->
            let
                id =
                    Id.init network (Data.normalizeIdentifier network a)
            in
            { model | network = Network.clearSelection model.network }
                |> loadAddressWithPosition True viewportCenter id
                |> and (selectAddress id)

        Route.Network network (Route.Tx a) ->
            let
                id =
                    Id.init network (Data.normalizeTxIdentifier network a)
            in
            { model | network = Network.clearSelection model.network }
                |> loadTxWithPosition viewportCenter True True id
                |> and (selectTx id)

        Route.Network network (Route.Relation a b) ->
            let
                aId =
                    Id.init network (Data.normalizeIdentifier network a)

                bId =
                    Id.init network (Data.normalizeIdentifier network b)

                edgeId =
                    AggEdge.initId aId bId
            in
            { model | network = Network.clearSelection model.network }
                |> loadAddressWithPosition True viewportCenter aId
                |> and (loadAddressWithPosition True viewportCenter bId)
                |> and (selectAggEdge uc edgeId)
                |> and (setTracingMode AggregateTracingMode)

        Route.Path net list ->
            addPathToGraph uc model net { outgoing = True, autolinkInTraceMode = True } list

        Route.Actor actorId ->
            -- where an actor search result leads. Always fetched, even if
            -- loaded: only a message reaches the shell that opens the dialog
            ( model, [ fetchActorForDialog actorId ] )

        _ ->
            n model


updateByPluginOutMsg : Update.Config -> List Plugin.OutMsg -> Model -> ( Model, List Effect )
updateByPluginOutMsg uc outMsgs model =
    outMsgs
        |> List.foldl
            (\msg ( mo, eff ) ->
                case Log.log "outMsgPF" msg of
                    PluginInterface.OutMsgsPathfinder (PluginInterface.ShowPathsInPathfinder net paths) ->
                        addPathsToGraph uc mo net { outgoing = True, autolinkInTraceMode = False } paths
                            |> Tuple.mapSecond ((++) eff)

                    PluginInterface.OutMsgsPathfinder (PluginInterface.ShowPathsInPathfinderWithConfig net c paths) ->
                        addPathsToGraph uc mo net { outgoing = c.outgoing, autolinkInTraceMode = False } paths
                            |> Tuple.mapSecond ((++) eff)

                    PluginInterface.UpdateAddresses { currency, address } pmsg ->
                        let
                            pId =
                                ( currency, address )
                        in
                        ( { mo
                            | network = Network.updateAddress pId (Plugin.updateAddress pmsg) mo.network
                          }
                        , eff
                        )

                    PluginInterface.UpdateAddressesByRootAddress { currency, address } pmsg ->
                        model.clusters
                            |> Dict.toList
                            |> List.filterMap
                                (\( cid, cluster ) ->
                                    cluster
                                        |> RemoteData.toMaybe
                                        |> Maybe.map (pair cid)
                                )
                            |> List.Extra.find
                                (\( _, e ) ->
                                    e.currency == currency && e.rootAddress == address
                                )
                            -- use the dict key (the fresh-aware id the cluster
                            -- was requested with) rather than re-deriving from
                            -- the record
                            |> Maybe.map first
                            |> Maybe.map
                                (\pId ->
                                    ( { mo
                                        | network = Network.updateAddressesByClusterId pId (Plugin.updateAddress pmsg) mo.network
                                      }
                                    , eff
                                    )
                                )
                            |> Maybe.withDefault ( mo, eff )

                    PluginInterface.UpdateAddressesByEntityPathfinder e pmsg ->
                        let
                            pId =
                                Id.initClusterIdFromRecord e
                        in
                        ( { mo
                            | network = Network.updateAddressesByClusterId pId (Plugin.updateAddress pmsg) mo.network
                          }
                        , eff
                        )

                    PluginInterface.GetEntitiesForAddresses _ _ ->
                        ( mo, eff )

                    PluginInterface.GetEntities _ _ ->
                        ( mo, eff )

                    PluginInterface.PushUrl _ ->
                        ( mo, eff )

                    PluginInterface.Back _ ->
                        ( mo, eff )

                    PluginInterface.Deserialize _ _ ->
                        ( mo, eff )

                    PluginInterface.SendToPort _ ->
                        ( mo, eff )

                    PluginInterface.ApiRequest _ ->
                        ( mo, eff )

                    PluginInterface.ShowDialog _ ->
                        ( mo, eff )

                    PluginInterface.CloseDialog ->
                        ( mo, eff )

                    PluginInterface.ShowNotification _ ->
                        ( mo, eff )

                    PluginInterface.OutMsgsPathfinder _ ->
                        ( mo, eff )
            )
            ( model, [] )


loadAddress : Bool -> Id -> Model -> ( Model, List Effect )
loadAddress autoLinkTxInTraceMode =
    loadAddressWithPosition autoLinkTxInTraceMode Auto


loadAddressWithPosition : Bool -> FindPosition -> Id -> Model -> ( Model, List Effect )
loadAddressWithPosition autoLinkTxInTraceMode position id model =
    let
        request =
            case Dict.get id model.prefetchedAddresses of
                Just data ->
                    -- a background prefetch already holds this address: replay
                    -- it through the normal arrival path, no request at all
                    ( { model | prefetchedAddresses = Dict.remove id model.prefetchedAddresses }
                    , [ BrowserGotAddressData
                            { id = id
                            , pos = position
                            , autoLinkTxInTraceMode = autoLinkTxInTraceMode
                            }
                            data
                            |> Task.succeed
                            |> Task.perform identity
                            |> CmdEffect
                      ]
                    )

                Nothing ->
                    ( -- don't add the address here because it is not loaded yet
                      --{ model | network = Network.addAddressWithPosition plugins position id model.network }
                      model
                    , [ BrowserGotAddressData
                            { id = id
                            , pos = position
                            , autoLinkTxInTraceMode = autoLinkTxInTraceMode
                            }
                            |> Api.GetAddressEffect
                                { currency = Id.network id
                                , address = Id.id id
                                , includeActors = True
                                }
                            |> ApiEffect
                      ]
                    )
    in
    Dict.get id model.network.addresses
        |> Maybe.map
            (\address ->
                case address.data of
                    RemoteData.Success _ ->
                        n model

                    RemoteData.Loading ->
                        n model

                    _ ->
                        request
            )
        |> Maybe.withDefault request


loadTxWithPosition : FindPosition -> Bool -> Bool -> Id -> Model -> ( Model, List Effect )
loadTxWithPosition pos autoLinkInTraceMode loadAddresses id model =
    ( model
    , BrowserGotTx
        { pos = pos
        , loadAddresses = loadAddresses
        , autoLinkInTraceMode = autoLinkInTraceMode
        , requestedTxHash = Id.id id
        }
        |> Api.GetTxEffect
            { currency = Id.network id
            , txHash = Id.id id
            , includeIo = True
            , tokenTxId = Nothing
            }
        |> ApiEffect
        |> List.singleton
    )


loadTx : Bool -> Bool -> Id -> Model -> ( Model, List Effect )
loadTx =
    loadTxWithPosition Auto


selectTx : Id -> Model -> ( Model, List Effect )
selectTx id model =
    case Dict.get id model.network.txs of
        Just tx ->
            let
                ( m1, eff ) =
                    unselect model
            in
            Network.updateTx id (s_selected True) m1.network
                |> flip s_network m1
                |> s_selection (SelectedTx id)
                |> bulkfetchTagsForTx tx
                |> Tuple.mapSecond ((++) eff)

        Nothing ->
            s_selection (WillSelectTx id) model
                |> n


selectAggEdge : Update.Config -> ( Id, Id ) -> Model -> ( Model, List Effect )
selectAggEdge _ id model =
    case Dict.get id model.network.aggEdges of
        Just _ ->
            let
                ( m1, eff ) =
                    unselect model
            in
            Network.updateAggEdge id (s_selected True) m1.network
                |> flip s_network m1
                |> s_selection (SelectedAggEdge id)
                |> n
                |> Tuple.mapSecond ((++) eff)

        Nothing ->
            s_selection (WillSelectAggEdge id) model
                |> n


{-| The icon's own click is swallowed, so a release in place is what selects:
a drag must not also open the swap's details.
-}
releaseConversionNode : DraggingOffset -> Model -> ( Model, List Effect )
releaseConversionNode nodeDrag model =
    if conversionNodeOffset nodeDrag.key model == nodeDrag.baseOffset then
        selectConversionEdge nodeDrag.key model

    else if model.config.snapToGrid then
        n { model | network = snapConversionNode nodeDrag.key model.network }

    else
        n model


{-| With grid snapping on, a dropped bridge or swap icon goes to the nearest
point of the grid nodes snap to (`Network.snapToGrid`).
-}
snapConversionNode : ( Id, Id ) -> Network -> Network
snapConversionNode key network =
    case ( ConversionEdgeView.restingIcon network.conversions key, Dict.get key network.conversions |> Maybe.andThen .nodeOffset ) of
        ( Just ( restX, restY ), Just offset ) ->
            let
                snap v step =
                    toFloat (round (v / (step * unit))) * (step * unit)

                ( x, y ) =
                    ( snap (restX + offset.x) nodeXOffset, snap (restY + offset.y) nodeYOffset )
            in
            Network.updateConversionEdge key (\edge -> { edge | nodeOffset = Just { x = x - restX, y = y - restY } }) network

        _ ->
            network


{-| The icon is never auto-placed, so the stored offset is where it is drawn.
-}
conversionNodeOffset : ( Id, Id ) -> Model -> { x : Float, y : Float }
conversionNodeOffset key model =
    Dict.get key model.network.conversions
        |> Maybe.andThen .nodeOffset
        |> Maybe.withDefault { x = 0, y = 0 }


selectConversionEdge : ( Id, Id ) -> Model -> ( Model, List Effect )
selectConversionEdge ( a, b ) model =
    let
        ( m1, eff ) =
            unselect model
    in
    Network.updateConversionEdge ( a, b ) (s_selected True) m1.network
        |> Network.updateTx a (s_hovered True)
        |> Network.updateTx b (s_hovered True)
        |> flip s_network m1
        |> s_selection (SelectedConversionEdge ( a, b ))
        |> n
        |> Tuple.mapSecond ((++) eff)


focusNeighborAddress : Update.Config -> Id -> Direction -> Model -> ( Model, List Effect )
focusNeighborAddress uc anchorId direction model =
    let
        -- Collect every graph-loaded address on the tx's `direction` side
        -- rather than the single "biggest" candidate from
        -- getAddressForDirection. That heuristic can pick an address that
        -- isn't on the graph (e.g. the biggest non-change output of a UTXO
        -- tx), which would make navigation skip over the neighbor we came
        -- from and get stuck.
        neighborId =
            Network.getTxsForAddress model.network direction anchorId
                |> List.concatMap Tx.listAddressesForTx
                |> List.filterMap
                    (\( d, addr ) ->
                        if d == direction && addr.id /= anchorId then
                            Just addr.id

                        else
                            Nothing
                    )
                |> List.head
    in
    case neighborId |> Maybe.andThen (\nid -> Dict.get nid model.network.addresses) of
        Just neighbor ->
            let
                ( m1, eff ) =
                    selectAddress neighbor.id model

                transform =
                    (uc.size
                        |> Maybe.map
                            (\{ width, height } ->
                                { width = width
                                , height = height
                                }
                            )
                        |> Maybe.map Transform.politeMove
                        |> Maybe.withDefault Transform.move
                    )
                        { x = neighbor.x * unit

                        -- Pan vertically as well: navigating to an existing
                        -- neighbor must keep the selection in view, otherwise
                        -- on tall graphs the selection jumps off-screen.
                        -- (Auto-expand into a *new* node keeps the current
                        -- vertical position, since the new node is placed at
                        -- the current level.)
                        , y = A.getTo neighbor.y * unit
                        , z = Transform.initZ
                        }
                        m1.transform
            in
            ( { m1 | transform = transform }, eff )

        Nothing ->
            n model


focusVerticalNeighborAddress : Update.Config -> Id -> Bool -> Model -> ( Model, List Effect )
focusVerticalNeighborAddress uc anchorId goingUp model =
    let
        minDy =
            nodeYOffset / 2

        xWeight =
            2

        neighbor =
            Dict.get anchorId model.network.addresses
                |> Maybe.andThen
                    (\anchor ->
                        let
                            anchorY =
                                A.getTo anchor.y
                        in
                        Dict.values model.network.addresses
                            |> List.filterMap
                                (\addr ->
                                    if addr.id == anchorId then
                                        Nothing

                                    else
                                        let
                                            dy =
                                                A.getTo addr.y - anchorY

                                            isAbove =
                                                dy <= -minDy

                                            isBelow =
                                                dy >= minDy
                                        in
                                        if (goingUp && isAbove) || (not goingUp && isBelow) then
                                            Just ( addr, abs dy + xWeight * abs (addr.x - anchor.x) )

                                        else
                                            Nothing
                                )
                            |> List.sortBy Tuple.second
                            |> List.head
                            |> Maybe.map Tuple.first
                    )
    in
    case neighbor of
        Just n_ ->
            let
                ( m1, eff ) =
                    selectAddress n_.id model

                transform =
                    (uc.size
                        |> Maybe.map
                            (\{ width, height } ->
                                { width = width
                                , height = height
                                }
                            )
                        |> Maybe.map Transform.politeMove
                        |> Maybe.withDefault Transform.move
                    )
                        { x = n_.x * unit
                        , y = A.getTo n_.y * unit
                        , z = Transform.initZ
                        }
                        m1.transform
            in
            ( { m1 | transform = transform }, eff )

        Nothing ->
            n model


selectAddress : Id -> Model -> ( Model, List Effect )
selectAddress id model =
    if model.selection == SelectedAddress id then
        n model

    else
        case Dict.get id model.network.addresses of
            Just _ ->
                let
                    ( m1, eff2 ) =
                        unselect model
                in
                Network.updateAddress id (s_selected True) m1.network
                    |> flip s_network m1
                    |> s_selection (SelectedAddress id)
                    |> pairTo eff2

            Nothing ->
                s_selection (WillSelectAddress id) model
                    |> n


unselectAddress : Id -> Network -> Network
unselectAddress a nw =
    Network.updateAddress a (s_selected False) nw


unhoverAddress : Id -> Network -> Network
unhoverAddress a nw =
    nw.addresses
        |> Dict.get a
        |> Maybe.andThen Address.getClusterId
        |> Maybe.map (\e -> Network.updateAddressesByClusterId e (s_clusterSiblingHovered False) nw)
        |> Maybe.withDefault nw
        |> Network.clearCrosschainSiblingsHovered


unselect : Model -> ( Model, List Effect )
unselect model =
    let
        unselectTx a nw =
            Network.updateTx a (s_selected False) nw

        unselectAggEdge a nw =
            Network.updateAggEdge a (s_selected False) nw

        unselectConversionEdge ( a, b ) nw =
            Network.updateConversionEdge ( a, b ) (s_selected False >> s_hovered False) nw
                |> Network.updateTx a (s_hovered False)
                |> Network.updateTx b (s_hovered False)

        network =
            case model.selection of
                SelectedConversionEdge id ->
                    unselectConversionEdge id model.network

                SelectedAddress a ->
                    unselectAddress a model.network

                SelectedTx a ->
                    unselectTx a model.network

                SelectedAggEdge a ->
                    unselectAggEdge a model.network

                MultiSelect aa ->
                    aa
                        |> List.foldl
                            (\m nw ->
                                case m of
                                    MSelectedAddress a ->
                                        unselectAddress a nw

                                    MSelectedTx a ->
                                        unselectTx a nw
                            )
                            model.network

                WillSelectTx _ ->
                    model.network

                WillSelectAddress _ ->
                    model.network

                WillSelectAggEdge _ ->
                    model.network

                NoSelection ->
                    model.network
    in
    ( network
        |> flip s_network model
        |> s_details Nothing
        |> s_selection NoSelection
        |> s_modPressed False
        |> s_shiftPressed False
    , []
    )


unhover : Model -> Model
unhover model =
    let
        network =
            case model.hovered of
                HoveredAddress a ->
                    unhoverAddress a model.network

                HoveredTx a ->
                    Network.setTxHovered a False model.network
                        |> Network.trySetHoverConversionLoop a False

                HoveredAggEdge a ->
                    Network.updateAggEdge a (s_hovered False) model.network

                HoveredConversionEdge ( a, b ) ->
                    Network.updateConversionEdge ( a, b ) (s_hovered False) model.network

                NoHover ->
                    model.network
    in
    network
        |> flip s_network model
        |> s_hovered NoHover


pushHistory : Msg -> Model -> ( Model, List Effect )
pushHistory msg model =
    if History.shallPushHistory msg model then
        forcePushHistory model

    else
        n model


forcePushHistory : Model -> ( Model, List Effect )
forcePushHistory model =
    let
        newHistory =
            makeHistoryEntry model
                |> History.push model.history

        isDirty =
            newHistory /= model.history
    in
    { model
        | history = newHistory
    }
        |> setDirty isDirty


setDirty : Bool -> Model -> ( Model, List Effect )
setDirty isDirty model =
    let
        isD =
            model.isDirty
                || isDirty
    in
    ( { model
        | isDirty = isD
      }
    , if isD then
        Ports.setDirty isD
            |> CmdEffect
            |> List.singleton

      else
        []
    )


setClean : Model -> ( Model, List Effect )
setClean model =
    ( { model | isDirty = False }
    , [ Ports.setDirty False
            |> CmdEffect
      ]
    )


makeHistoryEntry : Model -> Entry.Model
makeHistoryEntry model =
    { network = (unselect model |> Tuple.first |> unhover).network
    , annotations = model.annotations
    }


undoRedo : (History.Model Entry.Model -> Entry.Model -> Maybe ( History.Model Entry.Model, Entry.Model )) -> Model -> ( Model, List Effect )
undoRedo fun model =
    makeHistoryEntry model
        |> fun model.history
        |> Maybe.map
            (\( history, entry ) ->
                { model
                    | history = history
                    , network = entry.network
                    , selection = NoSelection
                    , annotations = entry.annotations
                }
            )
        |> Maybe.withDefault model
        |> flip pair
            [ Route.Root
                |> NavPushRouteEffect
            ]


fetchActorForDialog : String -> Effect
fetchActorForDialog id =
    BrowserGotActorForDialog id |> Api.GetActorEffect { actorId = id } |> ApiEffect


fetchActor : String -> Effect
fetchActor id =
    BrowserGotActor id |> Api.GetActorEffect { actorId = id } |> ApiEffect


bulkfetchTagsForTx : Tx -> Model -> ( Model, List Effect )
bulkfetchTagsForTx tx model =
    case tx.type_ of
        Tx.Utxo { raw } ->
            let
                addresses x =
                    x
                        |> Maybe.map (List.concatMap .address)
                        |> Maybe.withDefault []
                        |> List.map (Id.init raw.currency)
                        |> List.filter (flip Dict.member model.tagSummaries >> not)
            in
            addresses raw.inputs
                ++ addresses raw.outputs
                |> Set.fromList
                |> Set.toList
                |> bulkfetchTagsForAddresses raw.currency model

        _ ->
            n model


bulkfetchTagsForAddresses : String -> Model -> List Id -> ( Model, List Effect )
bulkfetchTagsForAddresses network model addr =
    ( { model
        | tagSummaries =
            addr
                |> List.foldl
                    -- (\a -> Dict.insert a LoadingTags)
                    (\id -> upsertTagSummary id LoadingTags)
                    model.tagSummaries
      }
    , List.Extra.greedyGroupsOf 100 addr
        |> List.map
            (\adr ->
                BrowserGotAddressesTags adr
                    |> Api.BulkGetAddressTagsEffect
                        { currency = network
                        , addresses = List.map Id.id adr
                        , pagesize = Just 1
                        , includeBestClusterTag = True
                        }
                    |> ApiEffect
            )
    )


isTagSummaryLoaded : Bool -> Dict Id HavingTags -> Id -> Bool
isTagSummaryLoaded includeBestClusterTag existing id =
    case Dict.get id existing of
        Just (HasTagSummaries _) ->
            True

        Just (HasTagSummaryOnlyWithCluster _) ->
            True

        Just (HasTagSummaryWithCluster _) ->
            includeBestClusterTag

        Just (HasTagSummaryWithoutCluster _) ->
            includeBestClusterTag == False

        Just NoTagsWithoutCluster ->
            includeBestClusterTag == False

        Just NoTags ->
            True

        _ ->
            False


{-| Bulk tag summaries for the ids not loaded yet. Nothing is requested on a
network whose backend serves no tags — the bulk endpoint answers 501 there, and
callers treat an empty effect list as "all loaded".
-}
fetchTagSummaryForIds : Bool -> Model -> (Bool -> List ( Id, Api.Data.TagSummary ) -> Msg) -> String -> List String -> List Effect
fetchTagSummaryForIds includeBestClusterTag model toMsg network ids =
    let
        idsToLoad =
            ids
                |> List.map (Id.init network)
                |> List.filter (isTagSummaryLoaded includeBestClusterTag model.tagSummaries >> not)
    in
    if List.isEmpty idsToLoad || not (supports NetworkCapabilities.Tags network model) then
        []

    else
        [ toMsg includeBestClusterTag
            |> Api.BulkGetAddressTagSummaryEffect { currency = network, addresses = idsToLoad |> List.map Id.id, includeBestClusterTag = includeBestClusterTag }
            |> ApiEffect
        ]


fetchTagSummaryForId : Bool -> Dict Id HavingTags -> Id -> Effect
fetchTagSummaryForId includeBestClusterTag existing id =
    let
        fetch =
            BrowserGotTagSummary includeBestClusterTag id
                |> Api.GetAddressTagSummaryEffect { currency = Id.network id, address = Id.id id, includeBestClusterTag = includeBestClusterTag }
                |> ApiEffect
    in
    if isTagSummaryLoaded includeBestClusterTag existing id then
        CmdEffect Cmd.none

    else
        fetch


addTagSummaryToModel : Bool -> Id -> Api.Data.TagSummary -> Model -> ( Model, List Effect )
addTagSummaryToModel includesBestClusterTag id data m =
    let
        hasClusterTagSummaryData =
            (data.tagCountIndirect |> Maybe.withDefault 0)
                > 0
                || (not <| Dict.isEmpty data.labelSummary)
                || (not <| Dict.isEmpty data.conceptTagCloud)
                || (data.bestLabel /= Nothing)
                || (data.bestActor /= Nothing)

        directTagCount =
            data.tagCount - Maybe.withDefault 0 data.tagCountIndirect

        d =
            if directTagCount > 0 && includesBestClusterTag then
                HasTagSummaryWithCluster data

            else if directTagCount > 0 && not includesBestClusterTag then
                HasTagSummaryWithoutCluster data

            else if directTagCount == 0 && includesBestClusterTag && hasClusterTagSummaryData then
                HasTagSummaryOnlyWithCluster data

            else if directTagCount == 0 && not includesBestClusterTag then
                NoTagsWithoutCluster

            else
                NoTags

        clusterTagsProbeEffect =
            case d of
                NoTags ->
                    if includesBestClusterTag then
                        m.network.addresses
                            |> Dict.get id
                            |> Maybe.andThen (.data >> RemoteData.toMaybe)
                            |> Maybe.map
                                (Data.addressCluster
                                    >> (\entityId ->
                                            Api.GetEntityAddressTagsEffect
                                                { currency = Id.network id
                                                , entity = entityId
                                                , pagesize = 1
                                                , nextpage = Nothing
                                                }
                                                (\tags ->
                                                    BrowserGotClusterTagsProbe id (not (List.isEmpty tags.addressTags))
                                                )
                                                |> ApiEffect
                                       )
                                )
                            |> Maybe.map List.singleton
                            |> Maybe.withDefault []

                    else
                        []

                _ ->
                    []
    in
    ( { m
        | tagSummaries = upsertTagSummary id d m.tagSummaries
      }
        |> updateTagDataOnAddress id
    , clusterTagsProbeEffect
        ++ (data.bestActor |> Maybe.map (List.singleton >> flip fetchActors m.actors) |> Maybe.withDefault [])
    )


fetchActorsForAddress : Api.Data.Address -> Dict String Api.Data.Actor -> List Effect
fetchActorsForAddress d existing =
    d.actors
        |> Maybe.map (List.filter (\l -> not (Dict.member l.id existing)))
        |> Maybe.map (List.map (.id >> fetchActor))
        |> Maybe.withDefault []


fetchActors : List String -> Dict String Api.Data.Actor -> List Effect
fetchActors d existing =
    d
        |> List.filter (\l -> not (Dict.member l existing))
        |> List.map fetchActor


getBiggestIOBy : (Api.Data.TxValue -> Bool) -> Maybe (List Api.Data.TxValue) -> Set String -> Maybe String
getBiggestIOBy includeIo io exceptAddresses =
    io
        |> Maybe.withDefault []
        |> List.filter includeIo
        |> List.filter (\x -> x.address |> Set.fromList |> Set.intersect exceptAddresses |> Set.isEmpty)
        |> List.sortBy (.value >> .value)
        |> List.reverse
        |> List.head
        |> Maybe.map .address
        |> Maybe.andThen List.head


getBiggestIO : Maybe (List Api.Data.TxValue) -> Set String -> Maybe String
getBiggestIO =
    getBiggestIOBy (always True)


isConsensusChangeOutput : List Api.Data.ConsensusEntry -> Api.Data.TxValue -> Bool
isConsensusChangeOutput consensusEntries output =
    let
        byAddress =
            List.Extra.find (\entry -> List.member entry.output.address output.address) consensusEntries
    in
    case output.index of
        Just outputIndex ->
            case List.Extra.find (\entry -> entry.output.index == outputIndex) consensusEntries of
                Just _ ->
                    True

                Nothing ->
                    byAddress /= Nothing

        Nothing ->
            byAddress /= Nothing


getBiggestNonChangeOutput : Api.Data.TxUtxo -> Set String -> Maybe String
getBiggestNonChangeOutput raw exceptAddresses =
    let
        consensusEntries =
            raw.heuristics
                |> Maybe.andThen .changeHeuristics
                |> Maybe.map .consensus
                |> Maybe.withDefault []
    in
    getBiggestIOBy (isConsensusChangeOutput consensusEntries >> not) raw.outputs exceptAddresses
        |> Maybe.Extra.orElseLazy (\_ -> getBiggestIO raw.outputs exceptAddresses)


getAddressForDirection : Tx -> Direction -> Set String -> Maybe Id
getAddressForDirection tx direction exceptAddress =
    case tx.type_ of
        Tx.Utxo { raw } ->
            (case direction of
                Incoming ->
                    getBiggestIO raw.inputs exceptAddress

                Outgoing ->
                    getBiggestNonChangeOutput raw exceptAddress
            )
                |> Maybe.map (Id.init raw.currency)

        Tx.Account { raw } ->
            (case direction of
                Incoming ->
                    raw.fromAddress

                Outgoing ->
                    raw.toAddress
            )
                |> Id.init raw.network
                |> Just


addTx : Update.Config -> Id -> Direction -> Maybe Id -> Api.Data.Tx -> Model -> ( Model, List Effect )
addTx uc anchorAddressId direction addressId tx model =
    if Dict.member (Tx.getTxId tx) model.network.txs then
        -- Tx is already on the graph. Skip the layout work, but still link
        -- this tx to the anchor address's tx-set so a TxsLoading state
        -- (set by expandAddress before the workflow ran) resolves to a
        -- proper Txs set and the loading spinner clears.
        let
            txId =
                Tx.getTxId tx

            updateAnchorTxs addr =
                case direction of
                    Incoming ->
                        { addr | incomingTxs = PathfinderAddress.txsInsertId txId addr.incomingTxs }

                    Outgoing ->
                        { addr | outgoingTxs = PathfinderAddress.txsInsertId txId addr.outgoingTxs }
        in
        ( model
            |> s_network (Network.updateAddress anchorAddressId updateAnchorTxs model.network)
        , []
        )

    else
        let
            posNewTx =
                Network.NextTo ( direction, anchorAddressId )

            ( newTx, network ) =
                Network.addTxWithPosition model.config posNewTx tx model.network

            transform =
                (uc.size
                    |> Maybe.map
                        (\{ width, height } ->
                            { width = width
                            , height = height
                            }
                        )
                    |> Maybe.map Transform.politeMove
                    |> Maybe.withDefault Transform.move
                )
                    { x = newTx.x * unit

                    -- Pan horizontally only: keep the current vertical
                    -- position so auto-expand doesn't jump up/down.
                    , y = Transform.getCurrent model.transform |> .y
                    , z = Transform.initZ
                    }
                    model.transform

            newmodel =
                { model
                    | network = network
                    , transform = transform
                }

            address =
                Id.id anchorAddressId

            -- A CoinJoin breaks the link between its inputs and outputs, so
            -- the "biggest" address on the far side is not where the anchor's
            -- funds came from or went to. Land on the tx but place no address
            -- beyond it; picking one from the io table (which passes
            -- `addressId`) stays possible as a deliberate choice.
            stopsAtMixer =
                addressId
                    == Nothing
                    && (case newTx.type_ of
                            Tx.Utxo { raw } ->
                                Tx.isRawCoinJoin raw

                            Tx.Account _ ->
                                False
                       )

            -- TODO what if multisig?
            firstAddress =
                if stopsAtMixer then
                    Nothing

                else
                    addressId
                        |> Maybe.Extra.orElse
                            (getAddressForDirection newTx direction (Set.singleton address))

            mixerNotice =
                if stopsAtMixer then
                    [ TxTracingThroughMixer newTx.id
                        |> InfoError
                        |> ErrorEffect
                    ]

                else
                    []
        in
        firstAddress
            |> Maybe.map
                (\a ->
                    let
                        position =
                            NextTo ( direction, newTx.id )
                    in
                    loadAddressWithPosition True position a newmodel
                )
            |> Maybe.withDefault (n newmodel)
            |> and (autoLoadConversions Set.empty newTx)
            |> Tuple.mapSecond (\eff -> eff ++ mixerNotice)


checkSelection : Update.Config -> Model -> ( Model, List Effect )
checkSelection uc model =
    case model.selection of
        WillSelectTx id ->
            selectTx id model

        WillSelectAddress id ->
            selectAddress id model

        MultiSelect selections ->
            -- not using selectAddress/tx here since they deselect other stuff
            -- do some other steps.
            selections
                |> List.foldl
                    (\msel ( m, eff ) ->
                        case msel of
                            MSelectedAddress id ->
                                ( m |> s_network (Network.updateTx id (s_selected True) m.network), eff )

                            MSelectedTx id ->
                                ( m |> s_network (Network.updateTx id (s_selected True) m.network), eff )
                    )
                    ( model, [] )

        WillSelectAggEdge id ->
            selectAggEdge uc id model

        SelectedAddress _ ->
            n model

        SelectedConversionEdge _ ->
            n model

        SelectedTx _ ->
            n model

        SelectedAggEdge _ ->
            n model

        NoSelection ->
            n model


removeAddress : Id -> Model -> ( Model, List Effect )
removeAddress id model =
    Dict.get id model.network.addresses
        |> Maybe.map
            (\addr ->
                let
                    nw2 =
                        let
                            clusterId =
                                Address.getClusterId addr

                            onlyTwoClusterSiblingsOngraph =
                                clusterId
                                    |> Maybe.map (flip Network.getAddressIdsInCluster model.network)
                                    |> Maybe.map (List.length >> (==) 2)
                                    |> Maybe.withDefault False
                        in
                        clusterId
                            |> Maybe.map
                                (\clid ->
                                    if onlyTwoClusterSiblingsOngraph then
                                        Network.updateAddressesByClusterId clid (s_clusterColor Nothing) model.network

                                    else
                                        model.network
                                )
                            |> Maybe.withDefault model.network
                in
                { model
                    | network =
                        unhoverAddress id nw2
                            |> Network.deleteAddress id
                    , details =
                        case model.details of
                            Just (AddressDetails addressId _) ->
                                if addressId == id then
                                    Nothing

                                else
                                    model.details

                            _ ->
                                model.details
                    , selection =
                        case model.selection of
                            SelectedAddress addressId ->
                                if addressId == id then
                                    NoSelection

                                else
                                    model.selection

                            _ ->
                                model.selection
                }
                    |> removeIsolatedTransactions
            )
        |> Maybe.withDefault (n model)


removeTx : Id -> Model -> ( Model, List Effect )
removeTx id model =
    ( { model
        | network = Network.deleteTx id model.network
        , selection =
            case model.selection of
                SelectedAddress addressId ->
                    if addressId == id then
                        NoSelection

                    else
                        model.selection

                _ ->
                    model.selection
      }
    , []
    )


removeAggEdge : ( Id, Id ) -> Model -> ( Model, List Effect )
removeAggEdge id model =
    ( { model
        | network = Network.deleteAggEdge id model.network
        , selection =
            case model.selection of
                SelectedAggEdge aggId ->
                    if aggId == id then
                        NoSelection

                    else
                        model.selection

                _ ->
                    model.selection
      }
    , []
    )


isIsolatedTx : Model -> Tx -> Bool
isIsolatedTx model tx =
    case tx.type_ of
        Tx.Utxo x ->
            let
                keys =
                    Dict.keys x.outputs ++ Dict.keys x.inputs
            in
            not (List.any (\y -> Dict.member y model.network.addresses) keys)

        Tx.Account x ->
            not (Dict.member x.from model.network.addresses && Dict.member x.to model.network.addresses)


removeIsolatedTransactions : Model -> ( Model, List Effect )
removeIsolatedTransactions model =
    let
        idsToRemove =
            Dict.keys (Dict.filter (\_ v -> isIsolatedTx model v) model.network.txs)
    in
    List.foldl (\i ( m, _ ) -> removeTx i m) ( model, [] ) idsToRemove


multiSelect : Model -> List MultiSelectOptions -> Bool -> Model
multiSelect m sel keepOld =
    let
        newSelection =
            case m.selection of
                MultiSelect x ->
                    if keepOld then
                        List.Extra.unique (x ++ sel)

                    else
                        List.Extra.unique sel

                SelectedAddress oid ->
                    List.Extra.unique (MSelectedAddress oid :: sel)

                SelectedTx oid ->
                    List.Extra.unique (MSelectedTx oid :: sel)

                _ ->
                    sel

        liftedNewSelection =
            case newSelection of
                -- nothing in the box, or select all on an empty graph: no
                -- selection rather than a panel saying "0 selected"
                [] ->
                    NoSelection

                x :: [] ->
                    case x of
                        MSelectedAddress id ->
                            SelectedAddress id

                        MSelectedTx id ->
                            SelectedTx id

                _ ->
                    MultiSelect newSelection

        selectItem s item n =
            case item of
                MSelectedAddress id ->
                    Network.updateAddress id (s_selected s) n

                MSelectedTx id ->
                    Network.updateTx id (s_selected s) n

        nNet =
            List.foldl (selectItem True) (Network.clearSelection m.network) newSelection
    in
    { m | selection = liftedNewSelection, network = nNet }


toggleMultiSelect : Model -> MultiSelectOptions -> Model
toggleMultiSelect m item =
    let
        currentList =
            case m.selection of
                MultiSelect x ->
                    x

                SelectedAddress oid ->
                    [ MSelectedAddress oid ]

                SelectedTx oid ->
                    [ MSelectedTx oid ]

                _ ->
                    []

        newSelection =
            if List.member item currentList then
                List.filter ((/=) item) currentList

            else
                List.Extra.unique (item :: currentList)

        liftedNewSelection =
            case newSelection of
                [] ->
                    NoSelection

                x :: [] ->
                    case x of
                        MSelectedAddress id ->
                            SelectedAddress id

                        MSelectedTx id ->
                            SelectedTx id

                _ ->
                    MultiSelect newSelection

        selectItem s n =
            case s of
                MSelectedAddress id ->
                    Network.updateAddress id (s_selected True) n

                MSelectedTx id ->
                    Network.updateTx id (s_selected True) n

        nNet =
            List.foldl selectItem (Network.clearSelection m.network) newSelection
    in
    { m | selection = liftedNewSelection, network = nNet }


deserialize : Json.Decode.Value -> Result Json.Decode.Error Deserialized
deserialize =
    Json.Decode.index 0 Json.Decode.string
        |> Json.Decode.andThen
            (\str ->
                if str /= "pathfinder" then
                    Json.Decode.fail "no pathfinder graph data"

                else
                    Json.Decode.index 1 Json.Decode.string
                        |> Json.Decode.andThen deserializeByVersion
            )
        |> Json.Decode.decodeValue


deserializeByVersion : String -> Json.Decode.Decoder Deserialized
deserializeByVersion version =
    if version == "1" then
        Decode.Pathfinder1.decoder

    else
        Json.Decode.fail ("unknown version " ++ version)


{-| Legacy pf1 .gs files are arrays whose first element is a version string
("0.4.4", "0.4.5", "0.5.x" or "1.0.x"), unlike pathfinder's
["pathfinder", "1", ...]. The legacy decoders were removed together with the
old graph tool, so these files can only be recognized, not opened.
-}
isLegacyPf1GsFile : Json.Decode.Value -> Bool
isLegacyPf1GsFile data =
    Json.Decode.decodeValue (Json.Decode.index 0 Json.Decode.string) data
        |> Result.map
            (\version ->
                String.startsWith "0.4" version
                    || String.startsWith "0.5" version
                    || String.startsWith "1." version
            )
        |> Result.withDefault False


{-| Things on a network the backend does not serve (lite networks switched off,
or not granted to the account) are not requested: every such request comes back

1.  Their addresses still go on the graph, drawn faded like any unserved node,
    and their txs stay in `unloadedTxs`, so saving the graph keeps both.

The txs that are requested wait in `unloadedTxs` too, until their answer puts
them on the graph (`browserGotBulkTxs`).

-}
fromDeserialized : Update.Config -> Deserialized -> Model -> ( Model, List Effect )
fromDeserialized uc deserialized model =
    let
        served =
            .id >> Id.network >> Update.networkServed uc

        servedAddresses =
            List.filter served deserialized.addresses

        servedTxs =
            List.filter served deserialized.txs

        generation =
            model.generation + 1

        groupByNetworkWithField field =
            List.map field
                >> List.Extra.gatherEqualsBy first
                >> List.map (\( fst, more ) -> ( first fst, second fst :: List.map second more ))

        groupByNetwork =
            groupByNetworkWithField .id

        addressesRequests =
            servedAddresses
                |> groupByNetwork
                |> List.map
                    (\( currency, addresses ) ->
                        BrowserGotBulkAddresses generation
                            |> BulkGetAddressEffect
                                { currency = currency
                                , addresses = addresses
                                }
                            |> ApiEffect
                    )

        txsRequests =
            servedTxs
                |> groupByNetwork
                |> List.map
                    (\( currency, txs ) ->
                        { deserialized = deserialized
                        , network = currency
                        , generation = generation
                        }
                            |> BrowserGotBulkTxs
                            |> BulkGetTxEffect
                                { currency = currency
                                , txs = txs
                                }
                            |> ApiEffect
                    )

        -- Query every visible address pair, not just the saved aggEdges. The
        -- file's aggEdges list can be stale or incomplete (e.g. connections
        -- introduced after the save), so driving requests off the saved
        -- partners misses agg edges that exist in the API now. Pairs are
        -- ordered by id < nid so each pair is queried once; getRelations
        -- short-circuits when there are no partners.
        relationRequests =
            let
                addressIds =
                    servedAddresses |> List.map .id
            in
            addressIds
                |> List.concatMap
                    (\id ->
                        -- no relations capability: no pair-edge discovery (see fetchEgonet)
                        if not (supports NetworkCapabilities.Relations (Id.network id) model) then
                            []

                        else
                            let
                                others =
                                    addressIds
                                        |> List.filter
                                            (\nid ->
                                                id < nid && Id.network nid == Id.network id
                                            )
                            in
                            getRelations id Outgoing False others
                                ++ getRelations id Incoming False others
                    )

        ( newAndEmptyPathfinder, _ ) =
            Pathfinder.init
                { snapToGrid = Just model.config.snapToGrid
                , highlightClusterFriends = Just model.config.highlightClusterFriends
                , tracingMode = Just model.config.tracingMode
                , avoidOverlapingNodes = Just model.config.avoidOverlapingNodes
                , graphFilterLimit = Just model.graphFilter.limit
                , overviewHidden = Just (model.overview.visibility == Overview.Hidden)
                , recentSearches = model.search.recentSearches
                }
    in
    ( { newAndEmptyPathfinder
        | networkCapabilities = model.networkCapabilities
        , generation = generation
        , network =
            ingestAddresses model.config Network.init deserialized.addresses
                |> ingestAggEdges model.config deserialized.aggEdges
        , annotations = annotationsFromFile deserialized
        , history = History.init
        , name = deserialized.name
        , unloadedTxs = deserialized.txs
      }
        -- a .gs file stores no viewport: fit the view to the graph, wherever its nodes were saved
        |> fitGraph uc
    , txsRequests
        ++ addressesRequests
        ++ relationRequests
    )


{-| The annotations of a file's addresses and txs.

Builds before this one wrote the annotations of deleted nodes as well: those are
left out. They also left an annotation behind under `<hash>` when the API had
renamed its tx to `<hash>_I<n>` (see `browserGotBulkTxs`): it goes back to that
tx, if there is only one it can belong to and that has none of its own.

-}
annotationsFromFile : Deserialized -> Annotations.AnnotationModel
annotationsFromFile { addresses, txs, annotations } =
    let
        inFile =
            List.map .id addresses
                ++ List.map .id txs
                |> Set.fromList

        ( own, leftBehind ) =
            List.partition (\{ id } -> Set.member id inFile) annotations

        renamedTo id =
            txs
                |> List.map .id
                |> List.filter
                    (\txId ->
                        (Id.network txId == Id.network id)
                            && String.startsWith (Id.id id ++ "_I") (Id.id txId)
                    )
                |> List.Extra.unique

        reattached =
            leftBehind
                |> List.filterMap
                    (\annotation ->
                        case renamedTo annotation.id of
                            [ txId ] ->
                                Just { annotation | id = txId }

                            _ ->
                                Nothing
                    )
    in
    -- own last, so it wins
    List.foldl (\{ id, label, color } -> Annotations.set id label color)
        Annotations.empty
        (reattached ++ own)


{-| The txs of an opened graph arrived: they join the graph where the file put
them.

The API may serve a tx under another id than the one the file asks for
(`<hash>` becomes `<hash>_I<n>`); its annotation follows it there. Txs the
answer leaves out stay in `unloadedTxs`, and a notice says so.

-}
browserGotBulkTxs : Update.Config -> Deserializing -> List ( String, Api.Data.Tx ) -> Model -> ( Model, List Effect )
browserGotBulkTxs uc { deserialized, network } txs model =
    let
        servedIds =
            txs
                |> List.map (\( requested, tx ) -> ( Id.init network requested, Tx.getTxId tx ))

        answered =
            servedIds
                |> List.map first
                |> Set.fromList

        unloadedTxs =
            model.unloadedTxs
                |> List.filter (\{ id } -> not (Set.member id answered))

        leftOut =
            unloadedTxs
                |> List.filter (.id >> Id.network >> (==) network)
                |> List.length

        -- the txs of a loaded graph only join it now: fit the view
        -- again, so it covers them too (see fromDeserialized)
        updatedModel =
            { model
                | network = ingestTxs model.config model.network deserialized.txs txs
                , unloadedTxs = unloadedTxs
                , annotations =
                    List.foldl (\( requested, served ) -> Annotations.move requested served)
                        model.annotations
                        servedIds
            }
                |> fitGraph uc

        positionedByFile =
            deserialized.addresses
                ++ deserialized.txs
                |> List.map .id
                |> Set.fromList

        notice =
            if leftOut == 0 then
                []

            else
                [ Notification.infoDefault "gs-file-txs-not-loaded"
                    |> Notification.map
                        (s_title (Just "gs-file-networks-title")
                            >> s_variables [ String.fromInt leftOut ]
                        )
                    |> ShowNotificationEffect
                ]
    in
    -- Load Conversion Edges for new loaded transactions
    updatedModel.network.txs
        |> Dict.values
        |> List.foldl (\tx acc -> acc |> and (autoLoadConversions positionedByFile tx)) ( updatedModel, notice )


{-| Lays out the two legs of a conversion once both are on the graph: a
bridge left to right (`arrangeBridgeLegs`), a swap as a U-turn. Runs as soon
as the second leg arrives, so the legs show up where they belong, and again
once their addresses have loaded, for those that came in later. With grid
snapping on, the graph is snapped afterwards, unless a file positions nodes.
-}
arrangeConversion : Bool -> Set Id -> Api.Data.ExternalConversion -> Network -> Network
arrangeConversion snapToGrid keepPositionOf conv network =
    let
        mtxInput =
            ConversionEdge.findLegTx conv.fromNetwork conv.fromAssetTransfer network.txs

        mtxOutput =
            ConversionEdge.findLegTx conv.toNetwork conv.toAssetTransfer network.txs

        arrange txInput txOutput =
            let
                displacementFromTx =
                    4

                -- Several addresses on one side of a leg are stacked
                -- nodeYOffset apart, like findAddressCoordsNextToTx
                -- does, rather than all put on the same point, and an
                -- address goes down to the first spot no other node
                -- takes. Addresses positioned by a loaded file, or
                -- that another tx on the graph has, stay put: a tx
                -- with several swaps would otherwise drag the trader
                -- along with each, and put pools on top of each other.
                placeNextTo tx dx ids net =
                    let
                        txCoords =
                            Tx.toFinalCoords tx
                    in
                    ids
                        |> List.Extra.unique
                        |> List.filter (\id -> Dict.member id net.addresses && not (addressPlacedElsewhere keepPositionOf [ txInput.id, txOutput.id ] net id))
                        |> List.indexedMap Tuple.pair
                        |> List.foldl
                            (\( i, id ) acc ->
                                Network.updateAddress id
                                    (placeAt
                                        (firstFreeSpot acc
                                            [ id ]
                                            { x = txCoords.x + dx
                                            , y = txCoords.y + toFloat i * nodeYOffset
                                            }
                                        )
                                    )
                                    acc
                            )
                            net

                -- A swap is one owner's round trip through a pool:
                -- its legs share addresses, so they are laid out as a
                -- U-turn, the output leg mirrored below the input leg.
                uTurn =
                    network
                        -- input leg
                        |> placeNextTo txInput -displacementFromTx (Tx.getInputAddressIds txInput)
                        |> placeNextTo txInput displacementFromTx (Tx.getOutputAddressIds txInput)
                        -- output leg, mirrored
                        |> placeNextTo txOutput -displacementFromTx (Tx.getOutputAddressIds txOutput)
                        |> placeNextTo txOutput displacementFromTx (Tx.getInputAddressIds txOutput)

                legAddresses tx =
                    Tx.getInputAddressIds tx ++ Tx.getOutputAddressIds tx

                sharesAddress =
                    List.any (\id -> List.member id (legAddresses txOutput)) (legAddresses txInput)

                netOut =
                    if conv.conversionType == Api.Data.ExternalConversionConversionTypeBridgeTx && not sharesAddress then
                        arrangeBridgeLegs keepPositionOf (routeTxsOnGraph conv network) txInput txOutput network

                    else
                        uTurn
            in
            netOut
                -- Snapping the whole network would move the file's nodes too.
                |> (if snapToGrid && Set.isEmpty keepPositionOf then
                        Network.snapToGrid

                    else
                        identity
                   )
    in
    Maybe.map2 arrange mtxInput mtxOutput
        |> Maybe.withDefault network


{-| Lays a bridge out left to right, in the order the money moves, with its
route on the graph (`loadBridgeRoute`) before and after it:

    origin -> route tx -> router -> ... -> payer -> input leg -> bridge contract
        ~~Bridge TX~~ minter or solver -> output leg -> payee -> route tx -> ...

As a chain of address columns, each two joined by a tx or, between the legs'
sides, the Bridge TX link, which is as long as a tx edge (two node distances).
Only what the bridge brought along moves. A tx stays where it is when a loaded
file put it there (`keepPositionOf`) or the user opened it; an address stays
when the file put it there, the user started from it, or a tx on the graph
outside the chain has it as an input or output (the base tx of a bridge often
pays the route's first hop).

A column keeps the place of what stays in it: beside a tx that stays, or at an
address that stays. Every other column goes two node distances after the one
before it, or, left of the first that stays, before the one after it, and a tx
that moves goes midway between its two columns. So the chain reads left to
right from whatever stays, and a route hop between two addresses that stay
sits between them. With nothing staying, the input leg stays where it is.
The nodes that move go to the first row down where they overlap nothing else,
starting from the row of a tx of the chain that stays, if any. The addresses
beside a tx that stays start from its row instead, each going down to the
first spot free of other nodes, so one node in their way does not send the
rest of the chain off the row.

-}
arrangeBridgeLegs : Set Id -> { before : List Tx, after : List Tx } -> Tx -> Tx -> Network -> Network
arrangeBridgeLegs keepPositionOf route legIn legOut network =
    let
        chainIds =
            List.map .id (route.before ++ legIn :: legOut :: route.after)

        addressStays =
            addressPlacedElsewhere keepPositionOf chainIds network

        txStays tx =
            Set.member tx.id keepPositionOf || tx.isStartingPoint

        -- between columns i and i + 1; Nothing for the Bridge TX link
        connectors =
            List.map Just route.before ++ [ Just legIn, Nothing, Just legOut ] ++ List.map Just route.after

        -- the addresses before, between and after a run of txs
        joints txs =
            ((List.head txs |> Maybe.map Tx.getInputAddressIds |> Maybe.withDefault [])
                :: List.map2 (\a b -> Tx.getOutputAddressIds a ++ Tx.getInputAddressIds b) txs (List.drop 1 txs)
            )
                ++ [ List.Extra.last txs |> Maybe.map Tx.getOutputAddressIds |> Maybe.withDefault [] ]

        -- an address in the first column it turns up in only
        columns =
            joints (route.before ++ [ legIn ])
                ++ joints (legOut :: route.after)
                |> List.foldl
                    (\ids ( seen, acc ) ->
                        let
                            fresh =
                                List.Extra.unique ids |> List.filter (\id -> not (Set.member id seen))
                        in
                        ( Set.union seen (Set.fromList fresh), acc ++ [ fresh ] )
                    )
                    ( Set.empty, [] )
                |> second

        connectorAt i =
            List.Extra.getAt i connectors |> Maybe.Extra.join

        stayingTxAt i =
            connectorAt i |> Maybe.Extra.filter txStays

        -- where an address is, or, still loading for another tx, where it
        -- will be: next to that tx (findAddressCoordsNextToTx), so the
        -- chain need not wait for it and move later
        coordsOf id =
            Dict.get id network.addresses
                |> Maybe.map (\a -> { x = a.x, y = A.getTo a.y })
                |> Maybe.Extra.orElseLazy
                    (\_ ->
                        network.txs
                            |> Dict.values
                            |> List.filter (\t -> not (List.member t.id chainIds))
                            |> List.Extra.findMap
                                (\t ->
                                    if List.member id (Tx.getOutputAddressIds t) then
                                        Just (shiftX nodeXOffset (Tx.toFinalCoords t))

                                    else if List.member id (Tx.getInputAddressIds t) then
                                        Just (shiftX -nodeXOffset (Tx.toFinalCoords t))

                                    else
                                        Nothing
                                )
                    )

        shiftX dx c =
            { x = c.x + dx, y = c.y }

        stayingIn ids =
            ids
                |> List.filter addressStays
                |> List.filterMap coordsOf
                |> List.head

        -- what keeps column i in place, if anything
        heldAt i ids =
            (stayingTxAt (i - 1) |> Maybe.map (Tx.toFinalCoords >> shiftX nodeXOffset))
                |> Maybe.Extra.orElse (stayingTxAt i |> Maybe.map (Tx.toFinalCoords >> shiftX -nodeXOffset))
                |> Maybe.Extra.orElseLazy (\_ -> stayingIn ids)

        held =
            List.indexedMap heldAt columns

        posIn =
            Tx.toFinalCoords legIn

        legInColumn =
            List.length route.before

        ( firstHeld, firstX ) =
            held
                |> List.indexedMap Tuple.pair
                |> List.Extra.findMap (\( i, h ) -> Maybe.map (\c -> ( i, c.x )) h)
                |> Maybe.withDefault ( legInColumn, posIn.x - nodeXOffset )

        hop =
            2 * nodeXOffset

        columnXs =
            List.range 0 (firstHeld - 1)
                |> List.map (\i -> firstX - toFloat (firstHeld - i) * hop)
                |> (\before ->
                        List.drop (firstHeld + 1) held
                            |> List.foldl
                                (\h ( prev, acc ) ->
                                    let
                                        x =
                                            h |> Maybe.map .x |> Maybe.withDefault (prev + hop)
                                    in
                                    ( x, x :: acc )
                                )
                                ( firstX, [] )
                            |> second
                            |> List.reverse
                            |> (\after -> before ++ firstX :: after)
                   )

        columnX i =
            List.Extra.getAt i columnXs |> Maybe.withDefault posIn.x

        -- the row: a staying tx's, else the origin's, else the legs' ends'
        -- in the order the money reaches them, else the input leg's
        chainTxsStaying =
            (legIn :: legOut :: route.before ++ route.after)
                |> List.filter txStays

        rowOf =
            chainTxsStaying
                |> List.head
                |> Maybe.map Tx.toFinalCoords
                |> Maybe.Extra.orElseLazy
                    (\_ ->
                        [ 0, legInColumn, legInColumn + 3, legInColumn + 2, legInColumn + 1 ]
                            |> List.Extra.findMap (\i -> List.Extra.getAt i held |> Maybe.Extra.join)
                    )
                |> Maybe.Extra.orElseLazy (\_ -> held |> List.filterMap identity |> List.head)
                |> Maybe.withDefault posIn
                |> .y

        -- a tx that stays keeps the addresses beside it on its row
        txRowAt i =
            stayingTxAt (i - 1)
                |> Maybe.Extra.orElse (stayingTxAt i)
                |> Maybe.map (Tx.toFinalCoords >> .y)

        -- the addresses that move, by column
        movingIn ids =
            List.filter (\id -> Dict.member id network.addresses && not (addressStays id)) ids

        -- beside a tx that stays, on its row whatever `row` is: each goes
        -- down to the first spot free of other nodes instead
        besideStaying =
            columns
                |> List.indexedMap
                    (\i ids ->
                        txRowAt i
                            |> Maybe.map (\ty -> movingIn ids |> List.indexedMap (\j id -> ( id, { x = columnX i, y = ty + toFloat j * nodeYOffset } )))
                            |> Maybe.withDefault []
                    )
                |> List.concat

        -- the other moving nodes, one row further down per `row`
        plan row =
            let
                y =
                    rowOf + toFloat row * nodeYOffset
            in
            { txs =
                connectors
                    |> List.indexedMap
                        (\i ->
                            Maybe.Extra.filter (txStays >> not)
                                >> Maybe.map (\tx -> ( tx, { x = (columnX i + columnX (i + 1)) / 2, y = y } ))
                        )
                    |> List.filterMap identity
            , addresses =
                columns
                    |> List.indexedMap
                        (\i ids ->
                            if txRowAt i == Nothing then
                                movingIn ids |> List.indexedMap (\j id -> ( id, { x = columnX i, y = y + toFloat j * nodeYOffset } ))

                            else
                                []
                        )
                    |> List.concat
            }

        movingIds p =
            List.map (first >> .id) p.txs ++ List.map first p.addresses ++ List.map first besideStaying

        obstacles p =
            let
                moving =
                    movingIds p
            in
            (network.addresses
                |> Dict.toList
                |> List.filter (first >> (\id -> not (List.member id moving)))
                |> List.map (\( _, a ) -> { x = a.x, y = A.getTo a.y })
            )
                ++ (network.txs
                        |> Dict.toList
                        |> List.filter (first >> (\id -> not (List.member id moving)))
                        |> List.map (second >> Tx.toFinalCoords)
                   )

        clashes p =
            let
                others =
                    obstacles p
            in
            (List.map second p.txs ++ List.map second p.addresses)
                |> List.any (\c -> List.any (nodesClash c) others)

        chosen =
            List.range 0 40
                |> List.map plan
                |> List.Extra.find (clashes >> not)
                |> Maybe.withDefault (plan 0)
    in
    -- set, not animated there: an animation only runs for a node in
    -- animatedTxs/animatedAddresses, and a node done fading in had already
    -- left them, so it stopped short or stayed put
    network
        |> (\net -> List.foldl (\( tx, c ) -> Network.updateTx tx.id (placeAt c)) net chosen.txs)
        |> (\net -> List.foldl (\( id, c ) -> Network.updateAddress id (placeAt c)) net chosen.addresses)
        |> (\net -> List.foldl (\( id, c ) acc -> Network.updateAddress id (placeAt (firstFreeSpot acc [ id ] c)) acc) net besideStaying)


{-| Whether an address keeps its place when a conversion is laid out: a loaded
file put it there, the user started the graph from it, or a tx on the graph
other than the conversion's legs has it as an input or output.
-}
addressPlacedElsewhere : Set Id -> List Id -> Network -> Id -> Bool
addressPlacedElsewhere keepPositionOf legIds network id =
    Set.member id keepPositionOf
        || (Dict.get id network.addresses |> Maybe.map .isStartingPoint |> Maybe.withDefault False)
        || (network.txs
                |> Dict.values
                |> List.any
                    (\t ->
                        not (List.member t.id legIds)
                            && (List.member id (Tx.getInputAddressIds t) || List.member id (Tx.getOutputAddressIds t))
                    )
           )


{-| Closer than a node and its label take.
-}
nodesClash : { x : Float, y : Float } -> { x : Float, y : Float } -> Bool
nodesClash a b =
    abs (a.x - b.x) < nodeXOffset - 1 && abs (a.y - b.y) < nodeYOffset


{-| `c`, or the first spot below it, a row at a time, that no node takes but
those in `ignore`.
-}
firstFreeSpot : Network -> List Id -> { x : Float, y : Float } -> { x : Float, y : Float }
firstFreeSpot network ignore c =
    let
        taken =
            (network.addresses
                |> Dict.toList
                |> List.filter (first >> (\id -> not (List.member id ignore)))
                |> List.map (\( _, a ) -> { x = a.x, y = A.getTo a.y })
            )
                ++ (network.txs
                        |> Dict.toList
                        |> List.filter (first >> (\id -> not (List.member id ignore)))
                        |> List.map (second >> Tx.toFinalCoords)
                   )
    in
    List.range 0 40
        |> List.map (\row -> { c | y = c.y + toFloat row * nodeYOffset })
        |> List.Extra.find (\spot -> not (List.any (nodesClash spot) taken))
        |> Maybe.withDefault c


placeAt : { x : Float, y : Float } -> { a | x : Float, y : A.Animation } -> { a | x : Float, y : A.Animation }
placeAt c node =
    { node | x = c.x, y = A.static c.y }


{-| Nodes in `keepPositionOf` are not rearranged once the conversion resolves:
those are the ones a loaded file has put somewhere.
-}
autoLoadConversions : Set Id -> Tx -> Model -> ( Model, List Effect )
autoLoadConversions keepPositionOf tx model =
    let
        -- The TRANSACTION's hash, not the sub-transfer identifier this node
        -- happens to carry. "Which conversions does this tx have" and "is this
        -- sub-transfer a leg of one" are different questions, and only the
        -- second one is scoped by `_I<n>`/`_T<n>`: asking with `<hash>_I0` --
        -- the native transfer of an account tx -- means asking whether the
        -- messaging FEE of a Stargate send is a bridge leg, which it is not.
        -- The legs are then matched by `fromAssetTransfer`/`toAssetTransfer`;
        -- swaps whose legs are other sub-txs are paired through their input leg.
        ( currency, txHash ) =
            case tx.type_ of
                Tx.Account atx ->
                    ( atx.raw.network, atx.raw.txHash )

                Tx.Utxo utxoTx ->
                    ( utxoTx.raw.currency, utxoTx.raw.txHash )
    in
    if not (supports NetworkCapabilities.Conversions currency model) then
        ( model, [] )

    else
        ( model
        , BrowserGotConversions keepPositionOf tx
            |> Api.GetConversionEffect
                { currency = currency
                , txHash = txHash
                }
            |> ApiEffect
            |> List.singleton
        )


{-| Loads the transfers a bridge row names as its route (`from_route`,
`to_route`) as ordinary txs with their addresses, so the contracts between the
user's own address and the bridge stay on the graph as transfer edges:

    origin -> route tx -> router -> route tx -> payer -> source leg ~~Bridge TX~~ ...

Each goes into a slot first (`bridgeRoutePositions`), from `source` and
`destination`, where the leg txs are (or, for a bridge drawn from its row,
would be: one node distance inside the payer and the payee; for a bridge drawn
as a note, a half row or a token the graph cannot show, beside the leg of the
side it knows, or the tx answered when that leg is not on the graph). Once it arrives,
it goes between its sender and receiver if both are on the graph, and the
bridge is laid out again with it (`BrowserGotRouteTx`, `arrangeBridgeLegs`).

A route tx on the graph is not requested again. One still on its way is: a
bridge paired twice before the answer (a file with several txs of one hash
asks for their conversions once per tx) asks twice, and the second answer
finds the tx on the graph. An answer for a graph replaced in the meantime (a
file opened, Restart) is dropped (`generation`).

A route tx asks for no conversions of its own: its tx hash is a leg's, so the
answer would be the conversions that drew it, paired again and the route
requested again, once per hop. The destination leg, which shares its hash with
the destination route, does not ask either.

-}
loadBridgeRoute : Set Id -> Api.Data.ExternalConversion -> { x : Float, y : Float } -> { x : Float, y : Float } -> Model -> ( Model, List Effect )
loadBridgeRoute keepPositionOf conversion source destination model =
    let
        load ( id, c ) ( m, eff ) =
            if Dict.member id m.network.txs then
                ( m, eff )

            else
                -- a leg's effect: a hop the API cannot serve (404, e.g. eth
                -- Cassandra behind the tip) ends quietly, no tx-not-found (D-27)
                ( m
                , BrowserGotRouteTx m.generation keepPositionOf conversion c
                    |> Api.GetConversionLegEffect
                        { currency = Id.network id
                        , txHash = Id.id id
                        }
                    |> ApiEffect
                    |> (\e -> eff ++ [ e ])
                )
    in
    bridgeRoutePositions conversion source destination
        |> List.foldl load (n model)


{-| A route tx arrived (`loadBridgeRoute`): it goes between its sender and
receiver if both are on the graph, else into its slot, each on the first spot
below that no node takes (inserting at a taken one would push that node aside,
`Network.freeSpaceAroundCoords`, a saved one too). It loads its addresses but
not its hash's conversions: those are what put it on the graph.

With both legs on the graph, the bridge is laid out again with it, and once
more when its addresses and the bridge's payer and payee have loaded, as the
legs are: an address that arrives after the last layout is placed by itself,
beside its tx but shifted off other edges. Each hop asks for that by itself,
so one that never arrives holds up no other.

-}
browserGotRouteTx : Update.Config -> Set Id -> Api.Data.ExternalConversion -> { x : Float, y : Float } -> Api.Data.Tx -> Model -> ( Model, List Effect )
browserGotRouteTx uc keepPositionOf conversion slot tx model =
    if Dict.member (Tx.getTxId tx) model.network.txs then
        n model

    else
        let
            between =
                case tx of
                    Api.Data.TxTxAccount t ->
                        Maybe.map2 (\a b -> { x = (a.x + b.x) / 2, y = A.getTo a.y })
                            (Dict.get (Id.init t.network t.fromAddress) model.network.addresses)
                            (Dict.get (Id.init t.network t.toAddress) model.network.addresses)

                    Api.Data.TxTxUtxo _ ->
                        Nothing

            spot =
                Maybe.withDefault slot between
                    |> firstFreeSpot model.network []

            ( newTx, network ) =
                Network.addTxWithPosition model.config (Fixed spot.x spot.y) tx model.network

            legsOnGraph =
                Maybe.Extra.isJust (ConversionEdge.findLegTx conversion.fromNetwork conversion.fromAssetTransfer network.txs)
                    && Maybe.Extra.isJust (ConversionEdge.findLegTx conversion.toNetwork conversion.toAssetTransfer network.txs)

            layOutOnceLoaded m =
                if legsOnGraph then
                    let
                        addressesLoaded =
                            (ConversionEdge.payerId conversion :: ConversionEdge.payeeId conversion :: Tx.getInputAddressIds newTx ++ Tx.getOutputAddressIds newTx)
                                |> List.Extra.unique
                                |> List.map Network.AddressIsLoaded
                                |> Network.AndCondition

                        ( eventualMessages, mcmd ) =
                            m.eventualMessages
                                |> EventualMessages.addMessage addressesLoaded (InternalConversionLoopAddressesLoaded keepPositionOf conversion)
                    in
                    ( { m
                        | eventualMessages = eventualMessages
                        , network = arrangeConversion m.config.snapToGrid keepPositionOf conversion m.network
                      }
                    , mcmd |> Maybe.map (CmdEffect >> List.singleton) |> Maybe.withDefault []
                    )

                else
                    n m
        in
        { model | network = network }
            |> checkSelection uc
            |> and (autoLoadAddresses False newTx)
            |> and layOutOnceLoaded


{-| The route transfers of a bridge row, each side in flow order: `from_route`
up to the source leg, `to_route` on from the destination leg.
-}
routeIds : Api.Data.ExternalConversion -> { before : List Id, after : List Id }
routeIds conversion =
    let
        ids network =
            Maybe.withDefault [] >> List.map (\transfer -> Id.init network (Data.normalizeTxIdentifier network transfer))
    in
    if conversion.conversionType /= Api.Data.ExternalConversionConversionTypeBridgeTx then
        { before = [], after = [] }

    else
        { before = ids conversion.fromNetwork conversion.fromRoute
        , after = ids conversion.toNetwork conversion.toRoute
        }


{-| Each route transfer of a bridge row (`loadBridgeRoute`) with where it goes.
-}
bridgeRoutePositions : Api.Data.ExternalConversion -> { x : Float, y : Float } -> { x : Float, y : Float } -> List ( Id, { x : Float, y : Float } )
bridgeRoutePositions conversion source destination =
    let
        -- a hop is a tx and the address it pays
        hop =
            2 * nodeXOffset

        place anchor toX ids =
            ids
                |> List.indexedMap (\i id -> ( id, { anchor | x = anchor.x + toX (List.length ids) i * hop } ))

        { before, after } =
            routeIds conversion
    in
    place source (\count i -> toFloat (i - count)) before
        ++ place destination (\_ i -> toFloat (i + 1)) after


{-| The route txs of a bridge on the graph, each side in flow order, as far
as they reach their leg unbroken: a hop beyond one that is missing (its
request failed) is not shown as paying the next.
-}
routeTxsOnGraph : Api.Data.ExternalConversion -> Network -> { before : List Tx, after : List Tx }
routeTxsOnGraph conversion network =
    let
        reaching =
            List.map (\id -> Dict.get id network.txs)
                >> List.Extra.takeWhile Maybe.Extra.isJust
                >> List.filterMap identity

        { before, after } =
            routeIds conversion
    in
    { before = before |> List.reverse |> reaching |> List.reverse
    , after = reaching after
    }


{-| Draws the bridge rows `ConversionEdge.drawsFromRow` picks from the rows
alone: an edge between each row's payer and payee (`Network.addRowConversion`)
and a load of whichever end is missing. No leg tx is fetched or added: the
backends serve none for a token outside the registry, and the txs containing
the legs would show their own counterparties and native values as if they were
the bridge's.

`tx` is the tx the rows were asked for; one end of each row is on its network.
An end this loads is placed next to it, the end on the tx's side right of the
tx and the other end below that end, as the two sides of a bridge are stacked
elsewhere, each on the first free row. The tx's own sender and receiver are not
loaded here: they are on the graph or on their way with the tx, and asking again
would double an expensive request. Ends a loaded file positions (`keepPositionOf`)
are the file's to load.

-}
drawConversionsFromRows : Set Id -> Tx -> List Api.Data.ExternalConversion -> ( Model, List Effect ) -> ( Model, List Effect )
drawConversionsFromRows keepPositionOf tx rows start =
    rows
        |> List.foldl (drawConversionFromRow keepPositionOf tx) ( start, Dict.empty )
        |> Tuple.first


drawConversionFromRow : Set Id -> Tx -> Api.Data.ExternalConversion -> ( ( Model, List Effect ), Dict Id { x : Float, y : Float } ) -> ( ( Model, List Effect ), Dict Id { x : Float, y : Float } )
drawConversionFromRow keepPositionOf tx conversion ( ( model, effects ), reserved ) =
    let
        txCoords =
            Tx.toFinalCoords tx

        hash =
            Tx.getRawBaseTxHashForTx tx |> ConversionEdge.legTxHash

        onTxSide legNetwork transfer =
            String.toLower legNetwork == String.toLower (Tx.getNetwork tx) && ConversionEdge.legTxHash transfer == hash

        ( near, far ) =
            if onTxSide conversion.toNetwork conversion.toAssetTransfer && not (onTxSide conversion.fromNetwork conversion.fromAssetTransfer) then
                ( ConversionEdge.payeeId conversion, ConversionEdge.payerId conversion )

            else
                ( ConversionEdge.payerId conversion, ConversionEdge.payeeId conversion )

        network =
            Network.addRowConversion conversion model.network

        onGraph id =
            Dict.get id network.addresses
                |> Maybe.map (\a -> { x = a.x, y = A.getTo a.y })

        -- where the tx's own sender and receiver go (findAddressCoordsNextToTx)
        besideTx id =
            if List.member id (Tx.getInputAddressIds tx) then
                Just { txCoords | x = txCoords.x - nodeXOffset }

            else if List.member id (Tx.getOutputAddressIds tx) then
                Just { txCoords | x = txCoords.x + nodeXOffset }

            else
                Nothing

        taken =
            (network.addresses |> Dict.values |> List.map (\a -> { x = a.x, y = A.getTo a.y }))
                ++ (network.txs |> Dict.values |> List.map Tx.toFinalCoords)
                ++ Dict.values reserved

        isFree c =
            not (List.any (\o -> abs (o.x - c.x) < 1 && abs (o.y - c.y) < 1) taken)

        freeBelow c =
            List.range 1 100
                |> List.map (\i -> { c | y = c.y + toFloat i * nodeYOffset })
                |> List.Extra.find isFree
                |> Maybe.withDefault { c | y = c.y + nodeYOffset }

        known id =
            onGraph id
                |> Maybe.Extra.orElse (Dict.get id reserved)
                |> Maybe.Extra.orElse (besideTx id)

        mustLoad id =
            known id == Nothing && not (Set.member id keepPositionOf)

        nearCoords =
            known near
                |> Maybe.withDefault (freeBelow { txCoords | x = txCoords.x + nodeXOffset })

        farCoords =
            known far
                |> Maybe.withDefault (freeBelow nearCoords)

        toLoad =
            [ ( near, nearCoords ), ( far, farCoords ) ]
                |> List.filter (first >> mustLoad)

        coordsOf id =
            if id == near then
                nearCoords

            else
                farCoords

        -- where the leg txs would be: one node distance inside payer and payee
        ( payerCoords, payeeCoords ) =
            ( coordsOf (ConversionEdge.payerId conversion), coordsOf (ConversionEdge.payeeId conversion) )
    in
    toLoad
        |> List.foldl
            (\( id, c ) ( acc, res ) ->
                ( acc |> and (loadAddressWithPosition False (Fixed c.x c.y) id)
                , Dict.insert id c res
                )
            )
            ( ( { model | network = network }, effects ), reserved )
        |> Tuple.mapFirst
            (and
                (loadBridgeRoute keepPositionOf
                    conversion
                    { payerCoords | x = payerCoords.x + nodeXOffset }
                    { payeeCoords | x = payeeCoords.x - nodeXOffset }
                )
            )


autoLoadAddresses : Bool -> Tx -> Model -> ( Model, List Effect )
autoLoadAddresses autoLinkInTraceMode tx model =
    let
        addresses =
            Tx.listAddressesForTx tx
                |> List.map first

        aggAddressAdd ( d, addressId ) =
            and (loadAddressWithPosition autoLinkInTraceMode (NextTo ( d, tx.id )) addressId)

        src =
            if List.member Incoming addresses then
                Nothing

            else
                getAddressForDirection tx Incoming Set.empty
                    |> Maybe.map (Tuple.pair Incoming)

        dst =
            if List.member Outgoing addresses then
                Nothing

            else
                tx
                    |> Tx.getInputAddressIds
                    |> List.map Id.id
                    |> Set.fromList
                    |> getAddressForDirection tx Outgoing
                    |> Maybe.map (Tuple.pair Outgoing)
    in
    [ src, dst ]
        |> List.filterMap identity
        |> List.foldl aggAddressAdd (n model)


updateAddressDetails : Id -> (AddressDetails.Model -> ( AddressDetails.Model, List Effect )) -> Model -> ( Model, List Effect )
updateAddressDetails id upd model =
    case model.details of
        Just (AddressDetails id_ ad) ->
            if id == id_ then
                let
                    ( addressViewDetails, eff ) =
                        upd ad
                in
                ( { model
                    | details =
                        addressViewDetails
                            |> AddressDetails id
                            |> Just
                  }
                , eff
                )

            else
                n model

        _ ->
            n model


upsertTagSummary : Id -> HavingTags -> Dict Id HavingTags -> Dict Id HavingTags
upsertTagSummary id newTagSummary dict =
    if Dict.member id dict then
        Dict.update id
            (Maybe.map
                (\curr ->
                    case ( curr, newTagSummary ) of
                        ( HasTagSummaries _, _ ) ->
                            curr

                        ( HasTagSummaryWithCluster wc, HasTagSummaryWithoutCluster woc ) ->
                            HasTagSummaries { withCluster = wc, withoutCluster = woc }

                        ( HasTagSummaryWithCluster _, HasTagSummaryWithCluster new ) ->
                            HasTagSummaryWithCluster new

                        ( HasTagSummaryWithoutCluster woc, HasTagSummaryWithCluster wc ) ->
                            HasTagSummaries { withCluster = wc, withoutCluster = woc }

                        ( HasTagSummaryWithoutCluster _, HasTagSummaryWithoutCluster new ) ->
                            HasTagSummaryWithoutCluster new

                        ( HasTagSummaryWithCluster x, NoTagsWithoutCluster ) ->
                            HasTagSummaryOnlyWithCluster x

                        ( NoTagsWithoutCluster, HasTagSummaryWithCluster wc ) ->
                            HasTagSummaryOnlyWithCluster wc

                        ( NoTagsWithoutCluster, NoTags ) ->
                            NoTags

                        ( HasClusterTagsOnlyButNoDirect, new ) ->
                            new

                        ( HasTags _, new ) ->
                            new

                        ( LoadingTags, new ) ->
                            new

                        ( NoTags, new ) ->
                            new

                        ( HasExchangeTagOnly, new ) ->
                            new

                        ( _, _ ) ->
                            curr
                )
            )
            dict

    else
        Dict.insert id newTagSummary dict


addOrRemoveTx : Maybe Id -> Id -> Model -> ( Model, List Effect )
addOrRemoveTx addressId txId model =
    Dict.get txId model.network.txs
        |> Maybe.map
            (\t ->
                let
                    delNw =
                        Network.deleteTx txId model.network
                in
                if addressId == Nothing then
                    n { model | network = delNw }

                else
                    Tx.listAddressesForTx t
                        |> List.map second
                        |> List.filterMap
                            (\a ->
                                if Just a.id == addressId then
                                    Nothing

                                else
                                    Dict.get a.id delNw.addresses
                            )
                        |> Network.deleteDanglingAddresses delNw
                        |> flip s_network model
                        |> n
            )
        |> Maybe.Extra.withDefaultLazy
            (\_ -> loadTx False (addressId /= Nothing) txId model)


addMarginPathfinder : BBox -> BBox
addMarginPathfinder bbox =
    { x = bbox.x - unit
    , y = bbox.y - unit * 3
    , width = bbox.width + (2 * unit)
    , height = bbox.height + (8 * unit)
    }


addMarginForExport : BBox -> BBox
addMarginForExport bb =
    let
        relMargin =
            0.0

        absMargin =
            20
    in
    { x = bb.x - absMargin - bb.width * relMargin
    , y = bb.y - absMargin - bb.height * relMargin
    , width = bb.width + absMargin * 2 + bb.width * relMargin * 2
    , height = bb.height + absMargin * 2 + bb.height * relMargin * 2
    }


bboxWithUnit : BBox -> BBox
bboxWithUnit bbox =
    { x = bbox.x * unit
    , y = bbox.y * unit
    , width = bbox.width * unit
    , height = bbox.height * unit
    }


getTagsForExport : Id -> TransactionTable.Model -> ( List Api.Data.TxAccount, Maybe String ) -> Model -> ( Model, List Effect )
getTagsForExport addressId table data model =
    let
        toMsg =
            \includesBestClusterTag result ->
                AddressDetails.BrowserGotBulkTagsForExport table data includesBestClusterTag result
                    |> AddressDetailsMsg addressId

        effects =
            data
                |> first
                |> List.concatMap (\tx -> [ tx.fromAddress, tx.toAddress ])
                |> Set.fromList
                |> Set.toList
                |> fetchTagSummaryForIds True model toMsg (Id.network addressId)
    in
    ( model
    , if List.isEmpty effects then
        -- Nothing left to fetch — every tag summary is already in the model, there
        -- are no rows at all, or the network serves no tags. Complete the export
        -- anyway: waiting on a response that will never come leaves the spinner
        -- turning forever.
        [ InternalEffect (toMsg True []) ]

      else
        effects
    )


{-| Maximum number of CSV rows a single UTXO transaction may contribute to the
graph export. Transactions exceeding this are reduced to their on-graph flows
(and truncated if still larger); see `Tx.utxoTxToAccountTxs`.
-}
graphTxsExportRowCap : Int
graphTxsExportRowCap =
    1000


{-| A single CSV row: a transaction flow plus a free-text note explaining when
the transaction's rows were cut (capped or filtered to visible in/outputs).
-}
type alias GraphTxsCsvRow =
    { account : Api.Data.TxAccount
    , note : String
    }


{-| Row-reduction options for the graph CSV export, given the user's choice of
exporting only visible in/outputs.
-}
graphTxsExportOptions : Bool -> { onlyVisibleIos : Bool, rowCap : Maybe Int }
graphTxsExportOptions onlyVisibleIos =
    { onlyVisibleIos = onlyVisibleIos
    , rowCap = Just graphTxsExportRowCap
    }


{-| Generate the graph transactions CSV export with current tag summaries
-}
generateGraphTxsExport : Update.Config -> Dialog.ExportArea -> Bool -> Model -> ( Model, List Effect )
generateGraphTxsExport uc exportSelection onlyVisibleIos model =
    let
        config =
            makeGraphTxsExportCSVConfig uc model.tagSummaries

        results =
            getTxsByExportSelection uc exportSelection model
                |> List.map (\tx -> ( tx, explodeTxToAccounts (graphTxsExportOptions onlyVisibleIos) uc.locale tx ))

        -- Note attached to every row of a transaction whose flows were cut.
        noteFor r =
            if r.capped then
                Locale.string uc.locale "csv-note-capped"

            else if r.reduced then
                Locale.string uc.locale "csv-note-visible-only"

            else
                ""

        csvRows =
            results
                |> List.concatMap
                    (\( _, r ) ->
                        let
                            note =
                                noteFor r
                        in
                        r.rows |> List.map (\account -> { account = account, note = note })
                    )

        cappedTxHashes =
            results
                |> List.filterMap
                    (\( tx, r ) ->
                        if r.capped then
                            Just (Tx.getRawBaseTxHashForTx tx)

                        else
                            Nothing
                    )

        ( exportCSV, eff ) =
            ExportCSV.gotData uc config ( csvRows, Nothing ) model.exportCSVGraph

        cappingEff =
            if List.isEmpty cappedTxHashes then
                []

            else
                [ cappingNotificationEffect uc.locale cappedTxHashes ]
    in
    ( { model | exportCSVGraph = exportCSV }, eff ++ cappingEff )


{-| Info notification telling the user that large transactions were capped in
the CSV export, listing the affected transaction hashes as additional details.
-}
cappingNotificationEffect : Locale.Model -> List String -> Effect
cappingNotificationEffect locale cappedTxHashes =
    Locale.interpolated locale
        "csv-export-capped-message"
        [ cappedTxHashes |> List.length |> String.fromInt ]
        |> Notification.infoDefault
        |> Notification.map (s_title (Just "csv-export-capped-title"))
        |> Notification.map (s_moreInfo cappedTxHashes)
        |> Notification.map (s_showClose True)
        |> ShowNotificationEffect


getTxsByExportSelection : Update.Config -> Dialog.ExportArea -> Model -> List Tx
getTxsByExportSelection uc area model =
    case area of
        Dialog.ExportAreaWhole ->
            Dict.values model.network.txs

        Dialog.ExportAreaVisible ->
            uc.size
                |> Maybe.map (getVisibleTxs model)
                |> Maybe.withDefault []

        Dialog.ExportAreaSelected ->
            getSelectedTxs model


{-| Config for exporting all graph transactions as CSV
-}
makeGraphTxsExportCSVConfig : Update.Config -> Dict Id HavingTags -> ExportCSV.Config GraphTxsCsvRow Effect
makeGraphTxsExportCSVConfig uc tagSummaries =
    ExportCSV.config
        { filename =
            Locale.string uc.locale "graph_transactions"
        , toCsv =
            graphTxsCsvRowToFields uc.locale tagSummaries
                >> Maybe.map (List.map (mapFirst (Locale.string uc.locale)))
        , numberOfRows = 10000
        , fetch = \_ -> CmdEffect Cmd.none
        , cmdToEff = Cmd.map (always NoOp) >> CmdEffect
        , notificationToEff = ShowNotificationEffect
        }
        |> ExportCSV.onCompleted (InternalEffect InternalExportGraphTxsCompleted)


{-| Convert a CSV row (flow + note) to its key/value fields, appending the Note
column that flags whether the transaction's flows were cut.
-}
graphTxsCsvRowToFields : Locale.Model -> Dict Id HavingTags -> GraphTxsCsvRow -> Maybe (List ( String, String ))
graphTxsCsvRowToFields locModel tagSummaries { account, note } =
    txAccountToCsvRow locModel tagSummaries account
        |> Maybe.map (\fields -> fields ++ [ ( "Note", Util.Csv.string note ) ])


{-| Convert a TxAccount to CSV row format, matching AddressDetails.prepareCSV format
-}
txAccountToCsvRow : Locale.Model -> Dict Id HavingTags -> Api.Data.TxAccount -> Maybe (List ( String, String ))
txAccountToCsvRow locModel tagSummaries raw =
    let
        network =
            raw.network

        tagSender =
            Id.init raw.currency raw.fromAddress
                |> flip Dict.get tagSummaries
                |> Maybe.andThen getTagsummary

        tagReceiver =
            Id.init raw.currency raw.toAddress
                |> flip Dict.get tagSummaries
                |> Maybe.andThen getTagsummary
    in
    Just
        (( "Tx_hash", Util.Csv.string raw.txHash )
            :: (if Data.isAccountLike network then
                    [ ( "Token_tx_id"
                      , raw.tokenTxId
                            |> Maybe.map Util.Csv.int
                            |> Maybe.withDefault (Util.Csv.string "")
                      )
                    ]

                else
                    []
               )
            ++ Util.Csv.valuesWithBaseCurrencyFloat "Value"
                raw.value
                locModel
                { network = network
                , asset = raw.currency
                }
            ++ [ ( "Currency", Util.Csv.string <| String.toUpper raw.currency )
               , ( "Height", Util.Csv.int raw.height )
               , ( "Timestamp_utc", Locale.timestampNormal { locModel | zone = Time.utc } <| Data.timestampToPosix raw.timestamp )
               , ( "Sending_address", Util.Csv.string raw.fromAddress )
               , ( "Sending_address_label"
                 , tagSender
                    |> Maybe.andThen .bestActor
                    |> Maybe.withDefault ""
                    |> Util.Csv.string
                 )
               , ( "Receiving_address", Util.Csv.string raw.toAddress )
               , ( "Receiving_address_label"
                 , tagReceiver
                    |> Maybe.andThen .bestActor
                    |> Maybe.withDefault ""
                    |> Util.Csv.string
                 )
               ]
        )


{-| Explode graph Tx into TxAccount records (one per input/output flow for UTXO).

`options` bounds and filters the rows a single UTXO tx may produce; see
`Tx.utxoTxToAccountTxs`. `capped` is `True` when the forced row cap truncated the
output, `reduced` when fewer than the full product was emitted (cap and/or the
visible-only filter). Account txs are never capped or reduced.

-}
explodeTxToAccounts : { onlyVisibleIos : Bool, rowCap : Maybe Int } -> Locale.Model -> Tx -> { rows : List Api.Data.TxAccount, capped : Bool, reduced : Bool }
explodeTxToAccounts options locale tx =
    case tx.type_ of
        Tx.Account accountTx ->
            let
                raw =
                    accountTx.raw

                feeRow =
                    raw.fee
                        |> Maybe.andThen
                            (\fee ->
                                if fee.value /= 0 then
                                    Just
                                        { raw
                                            | value = Data.negateValues fee
                                            , toAddress = Locale.string locale "fee"
                                        }

                                else
                                    Nothing
                            )
            in
            { rows = raw :: (feeRow |> Maybe.map List.singleton |> Maybe.withDefault [])
            , capped = False
            , reduced = False
            }

        Tx.Utxo utxoTx ->
            Tx.utxoTxToAccountTxs options (Just locale) utxoTx


getToAndFromAddresses : Update.Config -> Bool -> List Tx -> List ( String, String )
getToAndFromAddresses uc onlyVisibleIos =
    let
        feeAddress =
            Locale.string uc.locale "fee"
    in
    -- Reduce consistently with generateGraphTxsExport so we only fetch tag
    -- summaries for addresses that actually end up in the exported rows.
    List.concatMap (explodeTxToAccounts (graphTxsExportOptions onlyVisibleIos) uc.locale >> .rows)
        >> List.concatMap (\tx -> [ ( tx.currency, tx.fromAddress ), ( tx.currency, tx.toAddress ) ])
        >> List.filter (\( _, addr ) -> not (String.isEmpty addr) && addr /= feeAddress)


updateByExportMsg : Update.Config -> ExportDialog.Msg -> Dialog.ExportConfig msg -> Model -> ( Model, List Effect )
updateByExportMsg uc msg conf model =
    case msg of
        ExportDialog.UserClickedExport ->
            case conf.fileFormat of
                Dialog.ExportFormatCSV ->
                    exportGraphTxs uc conf model

                Dialog.ExportFormatPDF ->
                    exportGraphImage uc conf model

                Dialog.ExportFormatPNG ->
                    exportGraphImage uc conf model

        _ ->
            -- Port-reply messages (BrowserSentBBox, BrowserRenderedGraphForExport,
            -- BrowserSentExportGraphResult) are dispatched at the top-level
            -- Update so that they fire even when the user has closed the export
            -- dialog mid-flight. See Update.elm `ExportDialogMsg`.
            n model


exportGraphTxs : Update.Config -> Dialog.ExportConfig msg -> Model -> ( Model, List Effect )
exportGraphTxs uc conf model =
    -- First collect all addresses from transactions and check if we need to fetch tag summaries
    let
        allAddresses =
            getTxsByExportSelection uc conf.area model
                |> getToAndFromAddresses uc conf.onlyVisibleIos

        -- Group addresses by network for bulk fetching
        addressesByNetwork =
            allAddresses
                |> List.foldl
                    (\( network, addr ) acc ->
                        Dict.update network
                            (\existing ->
                                case existing of
                                    Nothing ->
                                        Just (Set.singleton addr)

                                    Just addrs ->
                                        Just (Set.insert addr addrs)
                            )
                            acc
                    )
                    Dict.empty

        -- Find addresses missing tag summaries
        missingByNetwork =
            addressesByNetwork
                |> Dict.toList
                |> List.filterMap
                    (\( network, addrs ) ->
                        let
                            missing =
                                addrs
                                    |> Set.toList
                                    |> List.filter
                                        (\addr ->
                                            Id.init network addr
                                                |> isTagSummaryLoaded True model.tagSummaries
                                                |> not
                                        )
                        in
                        if List.isEmpty missing then
                            Nothing

                        else
                            Just ( network, missing )
                    )

        config =
            makeGraphTxsExportCSVConfig uc model.tagSummaries

        ( newModel, _ ) =
            ExportCSV.update (ExportCSV.BrowserGotTime conf.time) config model.exportCSVGraph
                |> mapFirst (flip s_exportCSVGraph model)

        fetchEffects =
            missingByNetwork
                |> List.concatMap
                    (\( network, addrs ) ->
                        fetchTagSummaryForIds True model (BrowserGotTagSummariesForExportGraphTxsAsCSV conf.area conf.onlyVisibleIos) network addrs
                    )
    in
    if List.isEmpty fetchEffects then
        -- every tag summary is already loaded, or nothing can be fetched:
        -- proceed with the export
        generateGraphTxsExport uc conf.area conf.onlyVisibleIos newModel

    else
        ( newModel, fetchEffects )


exportGraphImage : Update.Config -> Dialog.ExportConfig msg -> Model -> ( Model, List Effect )
exportGraphImage _ conf model =
    let
        selector =
            case conf.area of
                Dialog.ExportAreaSelected ->
                    Just "g[data-selected=true]"

                Dialog.ExportAreaWhole ->
                    Just "g[data-selected]"

                Dialog.ExportAreaVisible ->
                    Nothing

        imgExp =
            { filename = conf.filename
            , fileFormat = conf.fileFormat
            , transparentBackground = conf.transparentBackground
            , keepSelectionHighlight = conf.keepSelectionHighlight
            }
    in
    { model
        | exportImage =
            PrepareImageForExport imgExp
                |> Just
    }
        |> n
        |> and
            (case selector of
                Just sel ->
                    \mo ->
                        Ports.getBBox ( "svg#" ++ graphId, sel )
                            |> CmdEffect
                            |> List.singleton
                            |> pair mo

                Nothing ->
                    exportGraph imgExp Nothing
            )



-- Helper function for transaction hover logic


handleTxHover : Id -> Model -> ( Model, List Effect )
handleTxHover id model =
    if model.hovered == HoveredTx id then
        n model

    else
        let
            hovered _ =
                let
                    unhovered =
                        unhover model
                in
                { unhovered
                    | network =
                        Network.setTxHovered id True unhovered.network
                            |> Network.trySetHoverConversionLoop id True
                    , hovered = HoveredTx id
                }
        in
        case model.details of
            Just (TxDetails txid _) ->
                if id /= txid then
                    hovered () |> n

                else
                    n model

            _ ->
                hovered () |> n


{-| Is `txId` the conversion's OUTPUT (to) leg?

Both the leg fetch and the leg ordering ask this, and they must agree or the
edge is built back to front. Network first, then the sub-tx id: a cross-chain
conversion is settled on a different network, so the network alone already
rules most candidates out, and the id then separates the two legs of a
same-network conversion (a dex swap has both legs inside one tx).

Deliberately phrased as "is it the OUTPUT leg", not "is it the input leg".
`fromAssetTransfer` names a SUB-transfer (`<hash>_T60`, `<hash>_I390`), while
the tx a user opened by its bare hash has the plain `<hash>` as its id, so a
positive test against the input leg misses and whatever the else branch assumes
becomes the answer. Assuming "input leg" there is right far more often: it is
the tx the graph already held, and the output leg is the one being fetched.

A native bridge leg names the bare hash (D-37), and then the whole tx, served
as its root transfer `<hash>_I<root trace>`, is that leg (`ConversionEdge.isLegTx`).

-}
isOutputLegOf : Api.Data.ExternalConversion -> Api.Data.Tx -> Bool
isOutputLegOf conversion tx =
    ConversionEdge.isLegTx tx conversion.toNetwork conversion.toAssetTransfer


{-| Puts the cursor in the annotation hovercard's label box, so opening the
hovercard lets the user type straight away.

It runs on every message of the annotation hovercard, not when the hovercard
is opened: the hovercard stays `visibility: hidden` until it has measured
itself (its own `getElement` round trips), and the browser silently ignores
`focus()` on a hidden element, without `Dom.focus` failing. The message that
carries the measurement is the one after which the box is visible. A window
resize sends one too, which puts the cursor back in the box while the
hovercard is open.

-}
focusAnnotationLabel : Effect
focusAnnotationLabel =
    Dom.focus "annotation-label-textbox"
        |> Task.attempt (\_ -> NoOp)
        |> CmdEffect
