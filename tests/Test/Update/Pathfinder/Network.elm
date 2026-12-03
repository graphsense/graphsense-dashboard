module Test.Update.Pathfinder.Network exposing (suite)

import Animation
import Api.Data
import Config.Pathfinder as Pathfinder exposing (HideForExport(..), TracingMode(..))
import Data.Api as Api
import Data.Pathfinder.Id as Id
import Data.Pathfinder.Network as Data
import Dict
import Expect exposing (Expectation)
import Init.Pathfinder.Network as Init
import Model.Direction exposing (Direction(..))
import Model.Pathfinder.Address exposing (Txs(..))
import Model.Pathfinder.Id as ModelId
import Model.Pathfinder.Network exposing (FindPosition(..), Network)
import Set
import Test exposing (Test)
import Tuple
import Update.Pathfinder.Network as Network


config : Pathfinder.Config
config =
    { snapToGrid = False
    , highlightClusterFriends = False
    , tracingMode = TransactionTracingMode
    , avoidOverlapingNodes = True
    , hideForExport = NoExport
    }


equal : Network -> Network -> Expectation
equal expected result =
    Expect.all
        [ \e -> Expect.equalDicts e.addresses result.addresses
        , \e -> Expect.equalDicts e.txs result.txs
        ]
        expected


equalIds : Network -> Network -> Expectation
equalIds expected result =
    Expect.all
        [ \e -> Expect.equalLists (e.addresses |> Dict.keys) (result.addresses |> Dict.keys)
        , \e -> Expect.equalLists (e.txs |> Dict.keys) (result.txs |> Dict.keys)
        ]
        expected


equalCoords : Network -> Network -> Expectation
equalCoords expected result =
    let
        toCoords a =
            { id = a.id
            , x = a.x
            , y = Animation.getTo a.y
            }

        resultTxs =
            result.txs |> Dict.values |> List.map toCoords

        resultAddresses =
            result.addresses |> Dict.values |> List.map toCoords
    in
    Expect.all
        [ \e -> Expect.equalLists (e.addresses |> Dict.values |> List.map toCoords) resultAddresses
        , \e -> Expect.equalLists (e.txs |> Dict.values |> List.map toCoords) resultTxs
        ]
        expected


{-| The shared fixtures carry a value of 0, which makes every output count as
an input (`Init.Pathfinder.Tx` splits them by the sign of the summed value).
-}
withNonZeroValues : Api.Data.TxUtxo -> Api.Data.TxUtxo
withNonZeroValues tx =
    let
        setValue =
            Maybe.map (List.map (\io -> { io | value = { fiatValues = [], value = 1 } }))
    in
    { tx | inputs = setValue tx.inputs, outputs = setValue tx.outputs }


suite : Test
suite =
    Test.describe "Update.Pathfinder.Network"
        [ Test.test "addAddress 1" <|
            \_ ->
                Network.addAddress config Id.address1 Data.empty
                    |> Tuple.second
                    |> equal Data.oneAddress
        , Test.test "addAddress 1 again" <|
            \_ ->
                Network.addAddress config Id.address1 Data.oneAddress
                    |> Tuple.second
                    |> equal Data.oneAddress
        , Test.test "addAddress 2" <|
            \_ ->
                Network.addAddress config Id.address2 Data.oneAddress
                    |> Tuple.second
                    |> equal Data.twoIndependentAddresses
        , Test.test "add outgoing Tx 1" <|
            \_ ->
                Network.addTx config (Api.Data.TxTxUtxo Api.tx1) Data.oneAddress
                    |> Tuple.second
                    |> equalIds Data.oneAddressWithOutgoingTx
        , Test.test "add outgoing Tx 1 again" <|
            \_ ->
                Network.addTx config (Api.Data.TxTxUtxo Api.tx1) Data.oneAddressWithOutgoingTx
                    |> Tuple.second
                    |> equal Data.oneAddressWithOutgoingTx
        , Test.test "add incoming Tx 1" <|
            \_ ->
                Network.addTx config (Api.Data.TxTxUtxo Api.tx2) Data.oneAddress
                    |> Tuple.second
                    |> equalCoords Data.oneAddressWithIncomingTx
        , Test.test "add incoming after outgoing Tx 1" <|
            \_ ->
                Network.addTx config (Api.Data.TxTxUtxo Api.tx2) Data.oneAddressWithOutgoingTx
                    |> Tuple.second
                    |> equalCoords Data.oneAddressWithTwoTxs
        , Test.test "addAddress 3" <|
            \_ ->
                Network.addAddress config Id.address3 Data.oneAddressWithOutgoingTx
                    |> Tuple.second
                    |> equalCoords Data.twoConnectedAddresses
        , Test.test "addAddress 3 again" <|
            \_ ->
                Network.addAddress config Id.address3 Data.twoConnectedAddresses
                    |> Tuple.second
                    |> equal Data.twoConnectedAddresses
        , Test.test "addAddress 4" <|
            \_ ->
                Network.addAddress config Id.address4 Data.twoConnectedAddresses
                    |> Tuple.second
                    |> equalCoords Data.one2TwoAddresses
        , Test.test "addAddress 4 again" <|
            \_ ->
                Network.addAddress config Id.address4 Data.one2TwoAddresses
                    |> Tuple.second
                    |> equal Data.one2TwoAddresses
        , Test.test "addAddress 5" <|
            \_ ->
                Network.addAddress config Id.address5 Data.one2TwoAddresses
                    |> Tuple.second
                    |> equalCoords Data.one2ThreeAddresses
        , Test.test "addAddress 5 again" <|
            \_ ->
                Network.addAddress config Id.address5 Data.one2ThreeAddresses
                    |> Tuple.second
                    |> equal Data.one2ThreeAddresses
        , Test.test "addTx 2" <|
            \_ ->
                Network.addTx config (Api.Data.TxTxUtxo Api.tx3) Data.one2ThreeAddresses
                    |> Tuple.second
                    |> equalCoords Data.one2TwoTxs2ThreeAddresses
        , Test.test "add overlapping tx+address" <|
            \_ ->
                Network.addTx config (Api.Data.TxTxUtxo Api.tx4) Data.one2TwoTxs2ThreeAddresses
                    |> Tuple.second
                    |> Network.addAddressWithPosition config (NextTo ( Outgoing, Id.tx4 )) Id.address8
                    |> Tuple.second
                    |> equalCoords Data.one2TwoTxs2ThreeAddressesWithOverlapping
        , Test.test "addresses added Below an address stack under it in its column" <|
            \_ ->
                -- Regression test: cluster addresses added from the address
                -- details table used the Auto position (x = 0, below the
                -- topmost node) instead of going below the selected address.
                let
                    network =
                        Init.init
                            |> Network.addAddressWithPosition config (Fixed 0 0) Id.address4
                            |> Tuple.second
                            |> Network.addAddressWithPosition config (Fixed 10 20) Id.address1
                            |> Tuple.second
                            |> Network.addAddressWithPosition config (Below Id.address1) Id.address2
                            |> Tuple.second
                            |> Network.addAddressWithPosition config (Below Id.address1) Id.address3
                            |> Tuple.second

                    coords id =
                        Dict.get id network.addresses
                            |> Maybe.map (\a -> ( a.x, Animation.getTo a.y ))
                in
                Expect.equalLists
                    [ Just ( 10, 20 )
                    , Just ( 10, 20 + Pathfinder.nodeYOffset )
                    , Just ( 10, 20 + 2 * Pathfinder.nodeYOffset )
                    ]
                    [ coords Id.address1, coords Id.address2, coords Id.address3 ]
        , Test.describe "first tx added next to an off-grid address stays on its row"
            -- Regression test: after a drag (snap to grid is off by default)
            -- an address can sit at any x. For some x, x + 4 - 4 /= x in
            -- floating point, so the anchor looked like a far-away node on the
            -- tx's row and avoidOverlappingEdges lifted the tx one row up.
            (List.concatMap
                (\x ->
                    let
                        txCoords direction apiTx =
                            Init.init
                                |> Network.addAddressWithPosition config (Fixed x 0) Id.address1
                                |> Tuple.second
                                |> Network.addTxWithPosition config (NextTo ( direction, Id.address1 )) (Api.Data.TxTxUtxo apiTx)
                                |> Tuple.first
                                |> (\tx -> ( tx.x, Animation.getTo tx.y ))
                    in
                    [ Test.test ("outgoing, address at x = " ++ String.fromFloat x) <|
                        \_ ->
                            txCoords Outgoing Api.tx1
                                |> Expect.equal ( x + Pathfinder.nodeXOffset, 0 )
                    , Test.test ("incoming, address at x = " ++ String.fromFloat x) <|
                        \_ ->
                            txCoords Incoming Api.tx2
                                |> Expect.equal ( x - Pathfinder.nodeXOffset, 0 )
                    ]
                )
                [ 0, 2.7, 5.55, 1.3, -7.15 ]
            )
        , Test.describe "first address added next to an off-grid tx stays on its row"
            -- Same rounding issue as above, one step further: the new
            -- address is placed at tx.x +/- nodeXOffset.
            (List.concatMap
                (\x ->
                    let
                        addressCoords direction apiTx newAddressId =
                            Init.init
                                |> Network.addAddressWithPosition config (Fixed x 0) Id.address1
                                |> Tuple.second
                                |> Network.addTxWithPosition config (NextTo ( direction, Id.address1 )) (Api.Data.TxTxUtxo apiTx)
                                |> (\( tx, network ) -> Network.addAddressWithPosition config (NextTo ( direction, tx.id )) newAddressId network)
                                |> Tuple.first
                                |> (\a -> ( a.x, Animation.getTo a.y ))
                    in
                    [ Test.test ("outgoing, address at x = " ++ String.fromFloat x) <|
                        \_ ->
                            addressCoords Outgoing (withNonZeroValues Api.tx1) Id.address3
                                |> Expect.equal ( x + Pathfinder.nodeXOffset + Pathfinder.nodeXOffset, 0 )
                    , Test.test ("incoming, address at x = " ++ String.fromFloat x) <|
                        \_ ->
                            addressCoords Incoming (withNonZeroValues Api.tx2) Id.address6
                                |> Expect.equal ( x - Pathfinder.nodeXOffset - Pathfinder.nodeXOffset, 0 )
                    ]
                )
                [ 0, 1.3, 0.1, 3.3, 1.1 ]
            )
        , Test.test "account self-loop tx + address added after: both incoming and outgoing Txs populated" <|
            \_ ->
                -- Regression test: when a self-loop account tx (sender == recipient)
                -- is added to the network before the address, adding the address
                -- must populate both incomingTxs and outgoingTxs. Previously only
                -- one side was populated, which left the other side as TxsNotFetched
                -- and caused the expand-handle spinner to get stuck forever (the
                -- subsequent expand click's response was a no-op because the tx
                -- was already in the network).
                let
                    selfTx =
                        { contractCreation = Nothing
                        , currency = ModelId.network Id.address1
                        , fee = Nothing
                        , fromAddress = ModelId.id Id.address1
                        , height = 100
                        , identifier = "selfloop-tx"
                        , isExternal = Nothing
                        , network = ModelId.network Id.address1
                        , timestamp = 0
                        , toAddress = ModelId.id Id.address1
                        , tokenTxId = Nothing
                        , txHash = "0xselfloop"
                        , txType = "account"
                        , value = Api.values
                        }

                    network =
                        Init.init
                            |> Network.addTx config (Api.Data.TxTxAccount selfTx)
                            |> Tuple.second
                            |> Network.addAddress config Id.address1
                            |> Tuple.second
                in
                case Dict.get Id.address1 network.addresses of
                    Just a ->
                        Expect.all
                            [ \x ->
                                case x.incomingTxs of
                                    Txs _ ->
                                        Expect.pass

                                    _ ->
                                        Expect.fail "incomingTxs should be Txs containing the self-loop tx"
                            , \x ->
                                case x.outgoingTxs of
                                    Txs _ ->
                                        Expect.pass

                                    _ ->
                                        Expect.fail "outgoingTxs should be Txs containing the self-loop tx"
                            ]
                            a

                    Nothing ->
                        Expect.fail "address was lost"
        , Test.test "deleteTx removes the tx from animatedTxs" <|
            \_ ->
                let
                    ( tx, network ) =
                        Network.addTx config (Api.Data.TxTxUtxo Api.tx1) Data.oneAddress
                in
                -- deleting a tx while its entry animation is still running must
                -- not leave its id behind in animatedTxs: a stale id keeps the
                -- onAnimationFrameDelta subscription alive forever (the only
                -- Set.remove sits behind a Dict.get that now fails), rendering
                -- the whole graph at 60fps for the rest of the session
                Network.deleteTx tx.id network
                    |> .animatedTxs
                    |> Expect.equalSets Set.empty
        , Test.test "deleteAddress removes the address from animatedAddresses" <|
            \_ ->
                let
                    network =
                        Init.init
                            |> Network.addAddress config Id.address1
                            |> Tuple.second
                in
                Network.deleteAddress Id.address1 network
                    |> .animatedAddresses
                    |> Expect.equalSets Set.empty
        ]
