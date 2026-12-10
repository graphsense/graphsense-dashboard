module Model.Pathfinder.FocusTest exposing (suite)

import Config.Pathfinder exposing (TracingMode(..))
import Expect
import Model.Pathfinder.Focus as Focus exposing (Summary(..))
import Model.Pathfinder.GraphFilter as GraphFilter
import Model.Pathfinder.Network exposing (Network)
import Set
import Support.GraphFilterFixture exposing (accountTx, addr, day, networkOf, txId, usd)
import Test exposing (Test, describe, test)


{-| x --t0 (day 5)--> a --t1 (day 10)--> b --t2 (day 20)--> c
b --t3 (day 1)--> e (leaves b before the funds from a arrived)
d stands alone.
-}
graph : Network
graph =
    networkOf [ "x", "a", "b", "c", "d", "e" ]
        [ accountTx "t0" "x" "a" "eth" (usd 1) (day 5)
        , accountTx "t1" "a" "b" "eth" (usd 1) (day 10)
        , accountTx "t2" "b" "c" "eth" (usd 1) (day 20)
        , accountTx "t3" "b" "e" "eth" (usd 1) (day 1)
        ]


run : Bool -> List String -> Maybe Focus.Result
run afterArrival anchors =
    Focus.apply TransactionTracingMode
        GraphFilter.emptyResult
        { anchors = List.map addr anchors, afterArrival = afterArrival }
        graph


nodes : Maybe Focus.Result -> List String
nodes =
    Maybe.map (.nodes >> Set.toList >> List.map (\id -> Tuple.second id))
        >> Maybe.withDefault []
        >> List.sort


suite : Test
suite =
    describe "Model.Pathfinder.Focus"
        [ test "one anchor: up- and downstream, the rest out of focus" <|
            \_ ->
                run False [ "b" ]
                    |> nodes
                    |> Expect.equal [ "a", "b", "c", "e", "t0", "t1", "t2", "t3", "x" ]
        , test "one anchor: counts addresses, without the anchor" <|
            \_ ->
                run False [ "a" ]
                    |> Maybe.map .summary
                    |> Expect.equal (Just (Around { downstream = 3, upstream = 1 }))
        , test "after arrival: a transfer that left before the funds came drops out" <|
            \_ ->
                run True [ "a" ]
                    |> nodes
                    |> Expect.equal [ "a", "b", "c", "t0", "t1", "t2", "x" ]
        , test "two anchors: only the paths between them" <|
            \_ ->
                run False [ "a", "c" ]
                    |> nodes
                    |> Expect.equal [ "a", "b", "c", "t1", "t2" ]
        , test "two anchors in the other order find the same path" <|
            \_ ->
                run False [ "c", "a" ]
                    |> Maybe.map .summary
                    |> Expect.equal (Just (Between { from = addr "a", to = addr "c", edges = 4 }))
        , test "two anchors without flow between them" <|
            \_ ->
                run False [ "a", "d" ]
                    |> Maybe.map .summary
                    |> Expect.equal (Just (NoFlowBetween (addr "a") (addr "d")))
        , test "what the filters hide is not followed" <|
            \_ ->
                Focus.apply TransactionTracingMode
                    { emptyResult | hiddenTxs = Set.singleton (txId "t2") }
                    { anchors = [ addr "a" ], afterArrival = False }
                    graph
                    |> nodes
                    |> Expect.equal [ "a", "b", "e", "t0", "t1", "t3", "x" ]
        , test "anchors no longer on the graph: no focus" <|
            \_ ->
                run False [ "gone" ]
                    |> Expect.equal Nothing
        ]


emptyResult : GraphFilter.Result
emptyResult =
    GraphFilter.emptyResult
