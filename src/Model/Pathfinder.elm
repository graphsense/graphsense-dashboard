module Model.Pathfinder exposing (Details(..), DraggingOffset, ExportImage(..), HavingTags(..), Hovered(..), ImageExport, Model, MultiAdd, addsToSelection, coordsWithUnit, getHavingTags, getImageExport, getSelectedTxs, getSortedConceptsByWeight, getTagSummary, getVisibleTxs, graphId, isLiteNetwork, shownPointerTool, supports, unit)

import Api.Data exposing (Actor, Cluster)
import AssocList
import Basics.Extra exposing (flip)
import Components.ExportCSV as ExportCSV
import Components.Tooltip as Tooltip
import Components.TransactionFilter as TransactionFilter
import Config.Pathfinder exposing (Config)
import Dict exposing (Dict)
import Model.Dialog as Dialog
import Model.Graph exposing (Dragging)
import Model.Graph.Coords exposing (Coords, isInBBox)
import Model.Graph.History as History
import Model.Graph.Transform as Transform
import Model.NetworkCapabilities as NetworkCapabilities exposing (NetworkCapabilities)
import Model.Pathfinder.AddressDetails as AddressDetails
import Model.Pathfinder.CheckingNeighbors as CheckingNeighbors
import Model.Pathfinder.Colors exposing (ScopedColorAssignment)
import Model.Pathfinder.ContextMenu exposing (ContextMenu)
import Model.Pathfinder.ConversionDetails exposing (ConversionDetailsModel)
import Model.Pathfinder.Deserialize exposing (DeserializedThing)
import Model.Pathfinder.Focus as Focus
import Model.Pathfinder.GraphFilter as GraphFilter
import Model.Pathfinder.Highlighting exposing (Highlighting)
import Model.Pathfinder.History.Entry as Entry
import Model.Pathfinder.Id exposing (Id, TxsFilterId)
import Model.Pathfinder.Network exposing (Network, NetworkConditions)
import Model.Pathfinder.Overview as Overview
import Model.Pathfinder.RelationDetails as RelationDetails
import Model.Pathfinder.SearchBox as SearchBox
import Model.Pathfinder.Selection exposing (MultiSelectOptions(..), Selection(..), SelectionList)
import Model.Pathfinder.Tools exposing (PointerTool(..), ToolbarHovercardModel)
import Model.Pathfinder.Tx as Tx exposing (Tx)
import Model.Pathfinder.TxDetails as TxDetails
import Model.Search as Search
import Msg.Pathfinder exposing (Msg)
import RemoteData exposing (WebData)
import Route.Pathfinder exposing (Route)
import Table
import Theme.Svg.GraphComponents as GraphComponents
import Tuple
import Util.Annotations exposing (AnnotationModel)
import Util.EventualMessages exposing (EventualMessages)
import Util.TooltipType exposing (TooltipType)


unit : Float
unit =
    GraphComponents.addressNodeNodeFrame_details.width


{-| Does the backend serve this feature on the given network?
-}
supports : NetworkCapabilities.Capability -> String -> Model -> Bool
supports capability network model =
    NetworkCapabilities.supports capability model.networkCapabilities network


{-| At least one feature is disabled on the given network.
-}
isLiteNetwork : String -> Model -> Bool
isLiteNetwork network model =
    NetworkCapabilities.isLiteNetwork model.networkCapabilities network


type alias Model =
    { route : Route
    , network : Network
    , actors : Dict String Actor
    , tagSummaries : Dict Id HavingTags
    , clusters : Dict Id (WebData Cluster)

    -- address details fetched in the background for the counterparties of
    -- prefetched next-txs; consumed (and removed) by loadAddressWithPosition
    , prefetchedAddresses : Dict Id Api.Data.Address

    -- txs of an opened graph that are not on the graph: their request has not
    -- answered yet, failed or left them out, or the backend does not serve
    -- their network (lite networks switched off, or not granted to the
    -- account). Written back out on save so the file keeps them
    , unloadedTxs : List DeserializedThing
    , colors : ScopedColorAssignment
    , annotations : AnnotationModel
    , dragging : Dragging Id
    , draggingAggEdgeLabel : Maybe DraggingOffset
    , draggingConversionNode : Maybe DraggingOffset
    , selection : Selection
    , hovered : Hovered
    , search : Search.Model
    , onGraphSearch : SearchBox.Model
    , graphFilter : GraphFilter.Model

    -- derived from onGraphSearch and graphFilter, see Model.Pathfinder.Highlighting
    , highlighting : Highlighting

    -- what `highlighting.filter` was computed from, see GraphFilter.inputs
    , filterInputs : Maybe GraphFilter.Inputs

    -- focus mode (F): view state like the filters, see Model.Pathfinder.Focus
    , focus : Maybe Focus.Model

    -- what `highlighting.focus` was computed from
    , focusInputs : Maybe Focus.Inputs
    , overview : Overview.Model
    , transform : Transform.Model Id
    , history : History.Model Entry.Model
    , details : Maybe Details
    , config : Config
    , networkCapabilities : NetworkCapabilities
    , pointerTool : PointerTool
    , modPressed : Bool
    , shiftPressed : Bool -- Shift+click adds to the selection like Ctrl/Cmd+click
    , modKeyPressCount : Int -- see RuntimeModKeyHeld
    , showShortcutHints : Bool
    , openSelectionLists : List SelectionList -- multi-selection panel lists shown
    , selectedTxsSort : Maybe Table.State -- multi-selection panel tx list; Nothing: newest first
    , showModSelecting : Bool -- see shownPointerTool
    , isDirty : Bool
    , helpDropdownOpen : Bool
    , toolbarHovercard : Maybe ToolbarHovercardModel
    , contextMenu : Maybe ContextMenu
    , name : String
    , checkingNeighbors : CheckingNeighbors.Model
    , eventualMessages : EventualMessages NetworkConditions Network Msg
    , exportCSV : ExportCSV.Model
    , exportCSVGraph : ExportCSV.Model
    , exportImage : Maybe ExportImage
    , txsFilters : AssocList.Dict TxsFilterId TransactionFilter.Settings
    , tooltip : Tooltip.Model TooltipType
    , multiAdd : Maybe MultiAdd

    -- counts the graphs opened (a file, Restart), so an answer requested
    -- for an earlier one is dropped (see `BrowserGotRouteTx` in Update.Pathfinder)
    , generation : Int
    }


{-| Several identifiers pasted into the search box at once, tracked from the
moment the searches go out until the last one has answered, so the outcome can
be reported to the user in one notification instead of not at all.

`pending` holds the terms still waiting for a search response. `total` counts
every token the paste contained, including the ones in `tooShort`, which never
reached the API.

-}
type alias MultiAdd =
    { pending : List String
    , total : Int
    , added : Int
    , notFound : List String
    , failed : List String
    , tooShort : List String
    }


{-| In-progress drag of an aggregate-edge value label. The user grabbed the
label at `start` (screen coords) when its offset was `baseOffset`; subsequent
mouse-move events update the edge's `labelOffset` to `baseOffset + Δ`, where
Δ is the transform-corrected mouse vector.

A swap-icon drag uses the same shape, updating the conversion edge's
`nodeOffset` instead.

-}
type alias DraggingOffset =
    { key : ( Id, Id )
    , start : Coords
    , baseOffset : { x : Float, y : Float }
    }


type HavingTags
    = LoadingTags
    | HasTagSummaryWithCluster Api.Data.TagSummary
    | HasTagSummaryWithoutCluster Api.Data.TagSummary
    | HasTagSummaryOnlyWithCluster Api.Data.TagSummary
    | HasTagSummaries { withCluster : Api.Data.TagSummary, withoutCluster : Api.Data.TagSummary }
    | HasExchangeTagOnly
    | HasClusterTagsOnlyButNoDirect
    | HasTags Bool -- whether includes an exchange tag
    | NoTagsWithoutCluster
    | NoTags


type Hovered
    = HoveredTx Id
    | HoveredAggEdge ( Id, Id )
    | HoveredConversionEdge ( Id, Id )
    | HoveredAddress Id
    | NoHover


type Details
    = AddressDetails Id AddressDetails.Model
    | TxDetails Id TxDetails.Model
    | RelationDetails ( Id, Id ) RelationDetails.Model
    | ConversionDetails ( Id, Id ) ConversionDetailsModel


type ExportImage
    = PrepareImageForExport ImageExport
    | ExportingImage ImageExport


type alias ImageExport =
    { filename : String
    , fileFormat : Dialog.ExportFormat
    , transparentBackground : Bool
    , keepSelectionHighlight : Bool
    }


getImageExport : ExportImage -> ImageExport
getImageExport ex =
    case ex of
        PrepareImageForExport e ->
            e

        ExportingImage e ->
            e


getHavingTags : Model -> Id -> HavingTags
getHavingTags model id_ =
    Dict.get id_ model.tagSummaries
        |> Maybe.withDefault NoTags


{-| The tool the toolbar shows as active. Holding Ctrl/Cmd makes a click select
like the selection tool does, so the toolbar says so: nothing else tells the
user the mode is on, or that it is stuck.
-}
shownPointerTool : Model -> PointerTool
shownPointerTool model =
    if model.modPressed && model.showModSelecting then
        Select

    else
        model.pointerTool


{-| Whether a click adds to the selection instead of replacing it: Ctrl/Cmd
or Shift held. Users from other tools expect Shift, so both work.
-}
addsToSelection : Model -> Bool
addsToSelection model =
    model.modPressed || model.shiftPressed


getSortedConceptsByWeight : Api.Data.TagSummary -> List String
getSortedConceptsByWeight =
    .conceptTagCloud
        >> Dict.toList
        >> List.sortBy (Tuple.second >> .weighted)
        >> List.map Tuple.first
        >> List.reverse


graphId : String
graphId =
    "graph"


coordsWithUnit : { a | x : Float, y : Float } -> { a | x : Float, y : Float }
coordsWithUnit a =
    { a | x = a.x * unit, y = a.y * unit }


getVisibleTxs : Model -> { d | width : Float, height : Float } -> List Tx
getVisibleTxs { transform, network } viewport =
    let
        bbox =
            Transform.getSettled transform
                |> Transform.coordsToBBox viewport
    in
    network.txs
        |> Dict.values
        |> List.filter (Tx.getCoords >> Maybe.map (coordsWithUnit >> isInBBox bbox) >> Maybe.withDefault False)


getSelectedTxs : Model -> List Tx
getSelectedTxs { network, selection } =
    (case selection of
        MultiSelect sel ->
            sel
                |> List.filterMap
                    (\s ->
                        case s of
                            MSelectedTx txId ->
                                Just txId

                            MSelectedAddress _ ->
                                Nothing
                    )

        SelectedTx txId ->
            [ txId ]

        _ ->
            []
    )
        |> List.filterMap (flip Dict.get network.txs)


getTagSummary : { a | tagSummaries : Dict Id HavingTags } -> Id -> Maybe Api.Data.TagSummary
getTagSummary model id =
    case Dict.get id model.tagSummaries of
        Just (HasTagSummaries { withCluster }) ->
            Just withCluster

        Just (HasTagSummaryWithCluster ts) ->
            Just ts

        Just (HasTagSummaryWithoutCluster ts) ->
            Just ts

        Just (HasTagSummaryOnlyWithCluster ts) ->
            Just ts

        _ ->
            Nothing
