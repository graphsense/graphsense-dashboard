module Scenario.OpenSelectionInNewTabTest exposing (suite)

{-| The address context menu's "Open in new tab" entry is enabled on a
multi-selection and then hands the whole selection to the browser. The
hand-over itself is a port, so the browser layer is where the new tab is
checked; here we pin that the entry is offered and that the command is issued,
and what the new tab makes of the payload (`Encode.Pathfinder.encodeSelection`,
which the handler sends, decoded as the new tab's `deserialized` port does).
-}

import Api.Data
import Data.Pathfinder.Id as Id
import Data.Pathfinder.Network as Network
import Dict
import Effect.Pathfinder exposing (Effect(..))
import Encode.Pathfinder
import Expect
import Html.Attributes
import Init.Pathfinder.Id as PathfinderId
import Model.Graph exposing (Dragging(..))
import Model.Graph.Transform as Transform
import Model.Pathfinder exposing (Model)
import Model.Pathfinder.ContextMenu as ContextMenu
import Model.Pathfinder.Deserialize exposing (DeserializedThing)
import Model.Pathfinder.Id exposing (Id)
import Model.Pathfinder.Selection exposing (MultiSelectOptions(..), Selection(..))
import Msg.Pathfinder exposing (Msg(..))
import Number.Bounded as Bounded
import RecordSetter exposing (s_network)
import Support.App as App exposing (App)
import Support.Env as Env
import Test exposing (Test, describe, test)
import Test.Html.Query as Query
import Test.Html.Selector as Selector
import Update.Pathfinder
import Update.Pathfinder.Network exposing (ingestAddresses, ingestTxs)


withMenu : Selection -> App
withMenu selection =
    App.init
        |> App.mapModel
            (\m ->
                { m
                    | network = Network.twoConnectedAddresses
                    , selection = selection
                    , contextMenu = Just ( { x = 10, y = 10 }, ContextMenu.AddressContextMenu Id.address1 )
                }
            )


multi : Selection
multi =
    MultiSelect [ MSelectedAddress Id.address1, MSelectedAddress Id.address3 ]


isCmd : Effect -> Bool
isCmd eff =
    case eff of
        CmdEffect _ ->
            True

        _ ->
            False


{-| An account-model fan-out: one source sends a tx to each of four
destinations, laid out source | txs | destinations.
-}
fanOutTx : Int -> ( String, Api.Data.Tx )
fanOutTx i =
    ( txHash i
    , Api.Data.TxTxAccount
        { contractCreation = Nothing
        , currency = "eth"
        , fee = Nothing
        , fromAddress = "0xsource"
        , height = 1
        , identifier = txHash i
        , isExternal = Nothing
        , network = "eth"
        , timestamp = 100
        , toAddress = destination i
        , tokenTxId = Nothing
        , txHash = txHash i
        , txType = "account"
        , value = { value = 1, fiatValues = [] }
        }
    )


txHash : Int -> String
txHash i =
    "0xtx" ++ String.fromInt i


destination : Int -> String
destination i =
    "0xdest" ++ String.fromInt i


eth : String -> Id
eth =
    PathfinderId.init "eth"


fanOut : List Int
fanOut =
    [ 1, 2, 3, 4 ]


placed : String -> Float -> Float -> DeserializedThing
placed id x y =
    { id = eth id, x = x, y = y, isStartingPoint = False, index = 0 }


fanOutGraph : Model
fanOutGraph =
    let
        m =
            App.model App.init
    in
    m
        |> s_network
            (ingestAddresses m.config
                m.network
                (placed "0xsource" 0 6 :: List.map (\i -> placed (destination i) 8 (toFloat i * 3)) fanOut)
                |> (\nw -> ingestTxs m.config nw (List.map (\i -> placed (txHash i) 4 (toFloat i * 3)) fanOut) (List.map fanOutTx fanOut))
            )


{-| The four txs and their destinations, without the source they share --
what the user reported -- handed over and loaded as the new tab does.
-}
handedOverWithoutSource : App
handedOverWithoutSource =
    let
        selection =
            fanOut
                |> List.concatMap (\i -> [ MSelectedTx (eth (txHash i)), MSelectedAddress (eth (destination i)) ])
    in
    case Encode.Pathfinder.encodeSelection selection fanOutGraph |> Update.Pathfinder.deserialize of
        Ok deserialized ->
            App.init
                |> App.mapModel (Update.Pathfinder.fromDeserialized Env.updateConfig deserialized >> Tuple.first)
                |> App.step
                    (BrowserGotBulkTxs
                        { deserialized = deserialized, network = "eth", generation = 1 }
                        (List.map fanOutTx fanOut)
                    )

        Err _ ->
            App.init


expectEdgeOf : Int -> App -> Expect.Expectation
expectEdgeOf i app =
    App.html app
        |> Query.findAll
            [ Selector.attribute (Html.Attributes.attribute "data-testid" "gs-account-tx-edge")
            , Selector.attribute (Html.Attributes.attribute "data-testkey" ("eth" ++ txHash i))
            ]
        |> Query.first
        |> Query.has [ Selector.tag "path" ]


{-| Where the view is headed: a fit animates, so this is the transition's end.
-}
viewTarget : App -> ( Float, Float, Float )
viewTarget app =
    let
        coords =
            case (App.model app).transform.state of
                Transform.Transitioning { to } ->
                    to

                Transform.Settled c ->
                    c
    in
    ( coords.x, coords.y, Bounded.value coords.z )


suite : Test
suite =
    describe "open selection in new tab"
        [ describe "an account tx handed over without its source address"
            [ test "is on the new graph with its destination, without the source" <|
                \_ ->
                    -- with the source on the graph, the old "both ends or
                    -- nothing" edge would pass the edge tests below too
                    App.model handedOverWithoutSource
                        |> .network
                        |> (\nw -> ( Dict.keys nw.txs, Dict.keys nw.addresses ))
                        |> Expect.equal
                            ( List.map (txHash >> eth) fanOut |> List.sort
                            , List.map (destination >> eth) fanOut |> List.sort
                            )
            , test "draws its edge to the destination" <|
                \_ ->
                    handedOverWithoutSource
                        |> Expect.all (List.map expectEdgeOf fanOut)
            , test "is centered on the new graph" <|
                \_ ->
                    viewTarget handedOverWithoutSource
                        |> Expect.equal (viewTarget (App.step UserClickedFitGraph handedOverWithoutSource))
            , test "keeps the edge once the user has selected and deselected it" <|
                \_ ->
                    handedOverWithoutSource
                        |> App.step (UserPressedHotkey "a")
                        |> App.step (UserClickedGraph NoDragging)
                        |> Expect.all (List.map expectEdgeOf fanOut)
            ]
        , test "the entry is on the menu of a multi-selection" <|
            \_ ->
                withMenu multi
                    |> App.html
                    |> Query.has [ Selector.text "Open in new tab" ]
        , test "clicking it hands the selection to the browser" <|
            \_ ->
                withMenu multi
                    |> App.step (UserClickedContextMenuOpenInNewTab (ContextMenu.AddressContextMenu Id.address1))
                    |> App.expectEffect "the openGraphInNewTab port" isCmd
        , test "and closes the menu" <|
            \_ ->
                withMenu multi
                    |> App.step (UserClickedContextMenuOpenInNewTab (ContextMenu.AddressContextMenu Id.address1))
                    |> App.model
                    |> .contextMenu
                    |> Expect.equal Nothing
        ]
