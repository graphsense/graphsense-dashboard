module Init.Pathfinder exposing (init)

import AssocList
import Components.ExportCSV as ExportCSV
import Components.Tooltip as Tooltip
import Config.Pathfinder exposing (HideForExport(..), TracingMode(..))
import Dict
import Init.Graph.History as History
import Init.Graph.Transform as Transform
import Init.Pathfinder.Network as Network
import Init.Search as Search
import Model.Graph exposing (Dragging(..))
import Model.NetworkCapabilities as NetworkCapabilities
import Model.Pathfinder exposing (Hovered(..), Model)
import Model.Pathfinder.CheckingNeighbors as CheckingNeighbors
import Model.Pathfinder.Colors as Colors
import Model.Pathfinder.GraphFilter as GraphFilter
import Model.Pathfinder.Highlighting as Highlighting
import Model.Pathfinder.Network as Network
import Model.Pathfinder.Overview as Overview
import Model.Pathfinder.SearchBox as SearchBox
import Model.Pathfinder.Selection exposing (Selection(..))
import Model.Pathfinder.Tools exposing (PointerTool(..))
import Model.Search
import Msg.Pathfinder exposing (Msg(..))
import Route.Pathfinder as Route
import Util.Annotations as Annotations
import Util.EventualMessages as EventualMessages


init : { x | snapToGrid : Maybe Bool, highlightClusterFriends : Maybe Bool, tracingMode : Maybe TracingMode, avoidOverlapingNodes : Maybe Bool, graphFilterLimit : Maybe Float, overviewHidden : Maybe Bool, recentSearches : List Model.Search.ResultLine } -> ( Model, Cmd Msg )
init us =
    let
        graphFilterInit =
            GraphFilter.init

        overviewInit =
            Overview.init
    in
    ( { route = Route.Root
      , network = Network.init
      , actors = Dict.empty
      , tagSummaries = Dict.empty
      , colors = Colors.init
      , annotations = Annotations.empty
      , clusters = Dict.empty
      , prefetchedAddresses = Dict.empty
      , unservedTxs = []
      , selection = NoSelection
      , hovered = NoHover
      , search = Search.initWithRecents (Search.initSearchAddressAndTxs Nothing) us.recentSearches
      , onGraphSearch = SearchBox.empty
      , graphFilter =
            us.graphFilterLimit
                |> Maybe.map (\limit -> { graphFilterInit | limit = limit })
                |> Maybe.withDefault graphFilterInit
      , highlighting = Highlighting.init
      , filterInputs = Nothing
      , focus = Nothing
      , focusInputs = Nothing
      , overview =
            if us.overviewHidden == Just True then
                { overviewInit | visibility = Overview.Hidden }

            else
                overviewInit
      , dragging = NoDragging
      , draggingAggEdgeLabel = Nothing
      , draggingConversionNode = Nothing
      , transform = Transform.init
      , history = History.init
      , details = Nothing
      , config =
            { snapToGrid = us.snapToGrid |> Maybe.withDefault False
            , highlightClusterFriends = us.highlightClusterFriends |> Maybe.withDefault True
            , tracingMode = us.tracingMode |> Maybe.withDefault TransactionTracingMode
            , avoidOverlapingNodes = us.avoidOverlapingNodes |> Maybe.withDefault True
            , hideForExport = NoExport
            }
      , networkCapabilities = NetworkCapabilities.none
      , pointerTool = Drag
      , modPressed = False
      , shiftPressed = False
      , modKeyPressCount = 0
      , showShortcutHints = False
      , openSelectionLists = []
      , selectedTxsSort = Nothing
      , showModSelecting = False
      , isDirty = False
      , helpDropdownOpen = False
      , toolbarHovercard = Nothing
      , contextMenu = Nothing
      , name = "graph"
      , checkingNeighbors = CheckingNeighbors.init
      , eventualMessages = EventualMessages.init Network.isConditionMet EventualMessagesHeartBeat
      , exportCSV = ExportCSV.init
      , exportCSVGraph = ExportCSV.init
      , exportImage = Nothing
      , txsFilters = AssocList.empty
      , tooltip = Tooltip.init
      , multiAdd = Nothing
      , generation = 0
      }
    , Cmd.none
    )
