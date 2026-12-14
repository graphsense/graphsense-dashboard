module Model.Pathfinder.Focus exposing
    ( Model, Result, Summary(..), Inputs
    , apply, inputs
    )

{-| Focus mode of the Pathfinder: follow the money from one node, or between
two, and grey out the rest of the graph.

One anchor: everything downstream and upstream of it. Two anchors: the paths
from one to the other (whichever direction has a path). More than two: up-
and downstream of all of them.

With `afterArrival` on, a hop only counts when its transaction happened no
earlier (downstream) or no later (upstream) than the funds reached the node:
the early trail drops out. The aggregated tracing mode has no times on its
edges, so there it follows every edge.

Like the on-graph filters it is view state: neither part of the undo
history nor saved in `.gs` files. What the filters hide is not followed.

@docs Model, Result, Summary, Inputs
@docs apply, inputs

-}

import Config.Pathfinder exposing (TracingMode(..))
import Dict exposing (Dict)
import Model.Direction exposing (Direction(..))
import Model.Pathfinder.GraphFilter as GraphFilter
import Model.Pathfinder.Id exposing (Id)
import Model.Pathfinder.Network exposing (Network)
import Model.Pathfinder.Tx as Tx
import RemoteData
import Set exposing (Set)


type alias Model =
    { anchors : List Id
    , afterArrival : Bool
    }


{-| `downstream` and `upstream` count addresses, not transactions.
-}
type Summary
    = Around { downstream : Int, upstream : Int }
    | Between { from : Id, to : Id, edges : Int }
    | NoFlowBetween Id Id


{-| `nodes`: addresses and transactions in focus; `aggEdges` and
`conversions`: the edges in focus of the aggregated mode and the swaps.
-}
type alias Result =
    { nodes : Set Id
    , aggEdges : Set ( Id, Id )
    , conversions : Set ( Id, Id )
    , summary : Summary
    }



-- the graph to walk


type alias Edge =
    { from : Id
    , to : Id

    -- seconds; Nothing: no time, always passes
    , time : Maybe Int

    -- what the edge stands for, to report it back
    , key : EdgeKey
    }


type EdgeKey
    = TxLeg
    | AggEdgeKey ( Id, Id )
    | ConversionKey ( Id, Id )


type alias Graph =
    { out : Dict Id (List Edge)
    , inn : Dict Id (List Edge)
    , edges : List Edge
    }


build : TracingMode -> GraphFilter.Result -> Network -> Graph
build mode hidden network =
    let
        edges =
            case mode of
                TransactionTracingMode ->
                    txEdges hidden network ++ conversionEdges hidden network

                AggregateTracingMode ->
                    aggEdges hidden network

        add get e =
            Dict.update (get e) (Maybe.withDefault [] >> (::) e >> Just)
    in
    { out = List.foldl (\e -> add .from e) Dict.empty edges
    , inn = List.foldl (\e -> add .to e) Dict.empty edges
    , edges = edges
    }


txEdges : GraphFilter.Result -> Network -> List Edge
txEdges hidden network =
    network.txs
        |> Dict.values
        |> List.filter (\tx -> not (Set.member tx.id hidden.hiddenTxs))
        |> List.concatMap
            (\tx ->
                let
                    time =
                        Just (Tx.getRawTimestamp tx)
                in
                Tx.listAddressesForTx tx
                    |> List.filter (\( _, a ) -> not (Set.member a.id hidden.hiddenAddresses))
                    |> List.map
                        (\( dir, a ) ->
                            case dir of
                                -- the address sends into the tx
                                Incoming ->
                                    { from = a.id, to = tx.id, time = time, key = TxLeg }

                                Outgoing ->
                                    { from = tx.id, to = a.id, time = time, key = TxLeg }
                        )
            )


{-| A swap or bridge joins its leg txs where they are on the graph, else the
addresses it is drawn between: a bridge drawn from its row alone is keyed by
`row:` ids that are no node, and a bridge's leg on the other chain is often
not loaded. Keyed by the leg txs only, focus never crossed such a bridge.
-}
conversionEdges : GraphFilter.Result -> Network -> List Edge
conversionEdges hidden network =
    let
        endpoint txId addressId =
            if Dict.member txId network.txs then
                txId

            else
                addressId
    in
    network.conversions
        |> Dict.toList
        |> List.filter (\( key, _ ) -> not (Set.member key hidden.hiddenConversions))
        |> List.map
            (\( ( input, output ), conversion ) ->
                { from = endpoint input conversion.inputAddressId
                , to = endpoint output conversion.outputAddressId
                , time =
                    Dict.get output network.txs
                        |> Maybe.map Tx.getRawTimestamp
                , key = ConversionKey ( input, output )
                }
            )


aggEdges : GraphFilter.Result -> Network -> List Edge
aggEdges hidden network =
    network.aggEdges
        |> Dict.toList
        |> List.filter (\( key, _ ) -> not (Set.member key hidden.hiddenAggEdges))
        |> List.concatMap
            (\( key, edge ) ->
                let
                    has dir =
                        case dir of
                            RemoteData.Success (Just _) ->
                                True

                            _ ->
                                False
                in
                (if has edge.a2b then
                    [ { from = edge.a, to = edge.b, time = Nothing, key = AggEdgeKey key } ]

                 else
                    []
                )
                    ++ (if has edge.b2a then
                            [ { from = edge.b, to = edge.a, time = Nothing, key = AggEdgeKey key } ]

                        else
                            []
                       )
            )



-- reachability


type Dir
    = Down
    | Up


{-| For every node reachable from the starts, the earliest time funds can
have arrived there (Down) or the latest time they can still leave (Up).
`Nothing` stands for "any time".
-}
reach : Bool -> Graph -> Dir -> List Id -> Dict Id (Maybe Int)
reach afterArrival graph dir starts =
    let
        startTimes =
            starts |> List.map (\s -> ( s, Nothing )) |> Dict.fromList
    in
    walk afterArrival graph dir starts startTimes


walk : Bool -> Graph -> Dir -> List Id -> Dict Id (Maybe Int) -> Dict Id (Maybe Int)
walk afterArrival graph dir queue times =
    case queue of
        [] ->
            times

        v :: rest ->
            let
                tv =
                    Dict.get v times |> Maybe.withDefault Nothing

                next =
                    case dir of
                        Down ->
                            Dict.get v graph.out |> Maybe.withDefault []

                        Up ->
                            Dict.get v graph.inn |> Maybe.withDefault []

                step e ( q, ts ) =
                    let
                        w =
                            case dir of
                                Down ->
                                    e.to

                                Up ->
                                    e.from
                    in
                    case passes afterArrival dir tv e.time of
                        Nothing ->
                            ( q, ts )

                        Just cand ->
                            case Dict.get w ts of
                                Nothing ->
                                    ( w :: q, Dict.insert w cand ts )

                                Just cur ->
                                    if better dir cand cur then
                                        ( w :: q, Dict.insert w cand ts )

                                    else
                                        ( q, ts )

                ( queue2, times2 ) =
                    List.foldl step ( rest, times ) next
            in
            walk afterArrival graph dir queue2 times2


{-| Whether an edge can be taken from a node reached at `tv`, and the time
the far end is reached at.
-}
passes : Bool -> Dir -> Maybe Int -> Maybe Int -> Maybe (Maybe Int)
passes afterArrival dir tv te =
    if not afterArrival then
        Just Nothing

    else
        case ( tv, te ) of
            ( _, Nothing ) ->
                Just tv

            ( Nothing, Just t ) ->
                Just (Just t)

            ( Just v, Just t ) ->
                case dir of
                    Down ->
                        if t >= v then
                            Just (Just t)

                        else
                            Nothing

                    Up ->
                        if t <= v then
                            Just (Just t)

                        else
                            Nothing


{-| Earlier is better downstream, later upstream; "any time" beats both.
-}
better : Dir -> Maybe Int -> Maybe Int -> Bool
better dir cand cur =
    case ( cand, cur ) of
        ( Nothing, Nothing ) ->
            False

        ( Nothing, Just _ ) ->
            True

        ( Just _, Nothing ) ->
            False

        ( Just c, Just u ) ->
            case dir of
                Down ->
                    c < u

                Up ->
                    c > u


okDown : Bool -> Dict Id (Maybe Int) -> Edge -> Bool
okDown afterArrival d e =
    Dict.member e.to d
        && (case Dict.get e.from d of
                Just tv ->
                    passes afterArrival Down tv e.time /= Nothing

                Nothing ->
                    False
           )


okUp : Bool -> Dict Id (Maybe Int) -> Edge -> Bool
okUp afterArrival u e =
    Dict.member e.from u
        && (case Dict.get e.to u of
                Just tv ->
                    passes afterArrival Up tv e.time /= Nothing

                Nothing ->
                    False
           )



-- result


apply : TracingMode -> GraphFilter.Result -> Model -> Network -> Maybe Result
apply mode hidden model network =
    let
        graph =
            build mode hidden network

        aa =
            model.afterArrival

        anchors =
            model.anchors
                |> List.filter
                    (\id -> Dict.member id network.addresses || Dict.member id network.txs)
    in
    case anchors of
        [] ->
            Nothing

        [ a, b ] ->
            let
                p =
                    between aa graph a b

                ( ( from, to ), chosen ) =
                    if List.isEmpty p then
                        ( ( b, a ), between aa graph b a )

                    else
                        ( ( a, b ), p )
            in
            Just
                (toResult (Set.fromList [ a, b ])
                    chosen
                    (if List.isEmpty chosen then
                        NoFlowBetween a b

                     else
                        Between { from = from, to = to, edges = List.length chosen }
                    )
                )

        _ ->
            let
                d =
                    reach aa graph Down anchors

                u =
                    reach aa graph Up anchors

                edges =
                    graph.edges
                        |> List.filter (\e -> okDown aa d e || okUp aa u e)

                -- addresses only: transactions are the hops between them
                addressesIn reached =
                    Dict.keys reached
                        |> List.filter (\id -> Dict.member id network.addresses && not (List.member id anchors))
                        |> List.length
            in
            Just
                (toResult (Set.fromList anchors)
                    edges
                    (Around
                        { downstream = addressesIn d
                        , upstream = addressesIn u
                        }
                    )
                )


between : Bool -> Graph -> Id -> Id -> List Edge
between aa graph a b =
    let
        d =
            reach aa graph Down [ a ]

        u =
            reach aa graph Up [ b ]
    in
    if not (Dict.member b d) then
        []

    else
        graph.edges
            |> List.filter (\e -> okDown aa d e && okUp aa u e)


toResult : Set Id -> List Edge -> Summary -> Result
toResult anchors edges summary =
    List.foldl
        (\e r ->
            let
                nodes =
                    r.nodes |> Set.insert e.from |> Set.insert e.to
            in
            case e.key of
                TxLeg ->
                    { r | nodes = nodes }

                AggEdgeKey k ->
                    { r | nodes = nodes, aggEdges = Set.insert k r.aggEdges }

                ConversionKey k ->
                    { r | nodes = nodes, conversions = Set.insert k r.conversions }
        )
        { nodes = anchors
        , aggEdges = Set.empty
        , conversions = Set.empty
        , summary = summary
        }
        edges


{-| What `apply` depends on, without positions, hover and selection flags:
equal inputs give an equal result, so the caller can skip `apply` while the
user only pans or drags.
-}
type alias Inputs =
    { model : Model
    , mode : TracingMode
    , hidden : GraphFilter.Result
    , txs : List Id
    , addresses : List Id
    , aggEdges : List ( ( Id, Id ), Bool, Bool )
    , conversions : List ( Id, Id )
    }


inputs : TracingMode -> GraphFilter.Result -> Model -> Network -> Inputs
inputs mode hidden model network =
    let
        loaded dir =
            case dir of
                RemoteData.Success (Just _) ->
                    True

                _ ->
                    False
    in
    { model = model
    , mode = mode
    , hidden = hidden
    , txs = Dict.keys network.txs
    , addresses = Dict.keys network.addresses
    , aggEdges =
        network.aggEdges
            |> Dict.toList
            |> List.map (\( k, e ) -> ( k, loaded e.a2b, loaded e.b2a ))
    , conversions = Dict.keys network.conversions
    }
