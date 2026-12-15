module Scenario.AlignHorizontallyTest exposing (suite)

{-| "Align horizontally" moves every selected node onto the median row of the
selection. The overlap pass that follows must move the nodes that were _not_
selected out of the way, never the aligned ones -- otherwise an unselected node
sitting in the same column just above the target row pushes the aligned node
back off it, and the command looks like it did nothing for that node.

Selected nodes that share a column cannot share a row. The k-th selected node
from the top of each column is aligned with the k-th of every other column, so
a selection whose rows already line up does not move at all.

-}

import Animation
import Api.Data
import Config.Pathfinder exposing (nodeXOffset, nodeYOffset)
import Dict exposing (Dict)
import Expect exposing (Expectation)
import Fixtures.Api as Fixture
import Init.Pathfinder.Address as Address
import Init.Pathfinder.Tx as Tx
import Json.Decode
import Model.Pathfinder.Id exposing (Id)
import Model.Pathfinder.Selection exposing (MultiSelectOptions(..), Selection(..))
import Msg.Pathfinder exposing (Msg(..))
import Support.App as App exposing (App)
import Test exposing (Test, describe, test)


left : Id
left =
    ( "btc", "left" )


right : Id
right =
    ( "btc", "right" )


bystander : Id
bystander =
    ( "btc", "bystander" )


{-| `left` and `right` are selected, two columns apart, four rows apart; their
median row is y = 2 \* nodeYOffset. `bystander` is not selected and sits in
`right`'s column half a row above that median.
-}
graph : App
graph =
    App.init
        |> App.mapModel
            (\m ->
                let
                    network =
                        m.network
                in
                { m
                    | network =
                        { network
                            | addresses =
                                Dict.fromList
                                    [ ( left, Address.init left { x = 0, y = 0 } )
                                    , ( right, Address.init right { x = 2 * nodeXOffset, y = 4 * nodeYOffset } )
                                    , ( bystander, Address.init bystander { x = 2 * nodeXOffset, y = 1.5 * nodeYOffset } )
                                    ]
                        }
                    , selection = MultiSelect [ MSelectedAddress left, MSelectedAddress right ]
                }
            )


yOf : Id -> App -> Maybe Float
yOf id app =
    App.model app
        |> .network
        |> .addresses
        |> Dict.get id
        |> Maybe.map (.y >> Animation.getTo)


aligned : App
aligned =
    App.step UserClickedContextMenuAlignHorizontally graph


{-| What the user had: four transactions in one column and their four
receiving addresses in the next, each pair on its own row, all eight selected.
The ids sort in the opposite order to the rows.
-}
pairsInRows : Api.Data.TxUtxo -> App
pairsInRows txData =
    let
        rows =
            List.range 0 3

        name kind row =
            kind ++ String.fromInt (3 - row)

        addressAt row =
            let
                id =
                    ( "btc", name "address" row )
            in
            ( id, Address.init id { x = 2 * nodeXOffset, y = toFloat row * nodeYOffset } )

        txAt row =
            let
                tx =
                    Tx.fromTxUtxoData row { txData | txHash = name "tx" row } { x = nodeXOffset, y = toFloat row * nodeYOffset }
            in
            ( tx.id, tx )

        addresses =
            List.map addressAt rows

        txs =
            List.map txAt rows
    in
    App.init
        |> App.mapModel
            (\m ->
                let
                    network =
                        m.network
                in
                { m
                    | network =
                        { network
                            | addresses = Dict.fromList addresses
                            , txs = Dict.fromList txs
                        }
                    , selection =
                        MultiSelect
                            (List.map (Tuple.first >> MSelectedAddress) addresses
                                ++ List.map (Tuple.first >> MSelectedTx) txs
                            )
                }
            )


{-| Every node's row, addresses and transactions alike.
-}
rowsOf : App -> Dict Id Float
rowsOf app =
    let
        network =
            App.model app |> .network
    in
    Dict.union
        (Dict.map (\_ a -> Animation.getTo a.y) network.addresses)
        (Dict.map (\_ t -> Animation.getTo t.y) network.txs)


{-| Selected addresses only, each at `( name, x, y )` in node units.
-}
selectedAt : List ( String, Float, Float ) -> App
selectedAt nodes =
    let
        addresses =
            List.map
                (\( name, x, y ) ->
                    let
                        id =
                            ( "btc", name )
                    in
                    ( id, Address.init id { x = x, y = y } )
                )
                nodes
    in
    App.init
        |> App.mapModel
            (\m ->
                let
                    network =
                        m.network
                in
                { m
                    | network = { network | addresses = Dict.fromList addresses }
                    , selection = MultiSelect (List.map (Tuple.first >> MSelectedAddress) addresses)
                }
            )


alignTwice : App -> { once : Dict Id Float, twice : Dict Id Float }
alignTwice app =
    let
        once =
            App.step UserClickedContextMenuAlignHorizontally app
    in
    { once = rowsOf once
    , twice = rowsOf (App.step UserClickedContextMenuAlignHorizontally once)
    }


withTx : (Api.Data.TxUtxo -> Expectation) -> Expectation
withTx f =
    case Json.Decode.decodeString Api.Data.txUtxoDecoder Fixture.txUtxo of
        Ok tx ->
            f tx

        Err error ->
            Expect.fail ("the tx fixture did not decode: " ++ Json.Decode.errorToString error)


suite : Test
suite =
    describe "align horizontally"
        [ test "leaves a selection whose rows already line up where it is" <|
            \_ ->
                withTx
                    (\tx ->
                        pairsInRows tx
                            |> App.step UserClickedContextMenuAlignHorizontally
                            |> rowsOf
                            |> Expect.equalDicts (rowsOf (pairsInRows tx))
                    )
        , test "aligning twice is the same as aligning once" <|
            \_ ->
                withTx
                    (\tx ->
                        let
                            once =
                                pairsInRows tx
                                    |> App.step UserClickedContextMenuAlignHorizontally
                        in
                        once
                            |> App.step UserClickedContextMenuAlignHorizontally
                            |> rowsOf
                            |> Expect.equalDicts (rowsOf once)
                    )
        , test "puts both selected nodes on the median row" <|
            \_ ->
                ( yOf left aligned, yOf right aligned )
                    |> Expect.equal ( Just (2 * nodeYOffset), Just (2 * nodeYOffset) )
        , test "moves the unselected node out of the way instead" <|
            \_ ->
                yOf bystander aligned
                    |> Expect.notEqual (Just (1.5 * nodeYOffset))
        , test "keeps the unselected node in its column" <|
            \_ ->
                App.model aligned
                    |> .network
                    |> .addresses
                    |> Dict.get bystander
                    |> Maybe.map .x
                    |> Expect.equal (Just (2 * nodeXOffset))
        , test "keeps the order within a column when the columns are uneven" <|
            \_ ->
                -- column a has two nodes, column b one far below: the median
                -- of the top rank (a0, b) lies below a1, the second rank
                selectedAt [ ( "a0", 0, 0 ), ( "a1", 0, nodeYOffset ), ( "b", 2 * nodeXOffset, 4 * nodeYOffset ) ]
                    |> App.step UserClickedContextMenuAlignHorizontally
                    |> rowsOf
                    |> (\rows -> Maybe.map2 (<) (Dict.get ( "btc", "a0" ) rows) (Dict.get ( "btc", "a1" ) rows))
                    |> Expect.equal (Just True)
        , test "aligning uneven columns twice is the same as aligning once" <|
            \_ ->
                selectedAt [ ( "a0", 0, 0 ), ( "a1", 0, nodeYOffset ), ( "b", 2 * nodeXOffset, 4 * nodeYOffset ) ]
                    |> alignTwice
                    |> (\{ once, twice } -> Expect.equalDicts once twice)
        , test "treats nodes off the grid but horizontally overlapping as one column" <|
            \_ ->
                -- x 1.9 and 2.1 round to different grid columns, but are
                -- closer than nodeXOffset, so the overlap pass sees a collision
                selectedAt [ ( "p", 1.9, 0 ), ( "q", 2.1, nodeYOffset ) ]
                    |> alignTwice
                    |> (\{ once, twice } -> Expect.equalDicts once twice)
        ]
