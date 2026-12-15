module Update.Pathfinder.Network exposing
    ( OverlapDistance(..)
    , addAddress
    , addAddressWithPosition
    , addConversion
    , addRowConversion
    , addTx
    , addTxWithPosition
    , aggEdgeNeedsData
    , animateAddresses
    , animateTxs
    , clearCrosschainSiblingsHovered
    , clearSelection
    , deleteAddress
    , deleteAggEdge
    , deleteDanglingAddresses
    , deleteTx
    , findAddressCoords
    , getYForPathFromX
    , ingestAddresses
    , ingestAggEdges
    , ingestTxs
    , insertFetchedEdge
    , resolveOverlapsExcept
    , rupsertAggEdge
    , setCrosschainSiblingsHovered
    , setTxHovered
    , snapToGrid
    , trySetHoverConversionLoop
    , updateAddress
    , updateAddressesByClusterId
    , updateAggEdge
    , updateConversionEdge
    , updateTx
    , upsertAggEdgeData
    )

import Animation as A exposing (Animation)
import Api.Data
import Basics.Extra exposing (flip, uncurry)
import Config.Pathfinder as Pathfinder exposing (addressRadius, nodeXOffset, nodeYOffset)
import Dict exposing (Dict)
import Init.Pathfinder.Address as Address
import Init.Pathfinder.AggEdge as AggEdge
import Init.Pathfinder.ConversionEdge as ConversionEdge
import Init.Pathfinder.Id as Id
import Init.Pathfinder.Tx as Tx
import List.Nonempty as NList
import Maybe.Extra
import Model.Direction as Direction exposing (Direction(..))
import Model.Graph.Coords as Coords exposing (Coords)
import Model.Pathfinder.Address exposing (Address, txsToSet)
import Model.Pathfinder.AggEdge exposing (AggEdge)
import Model.Pathfinder.ConversionEdge exposing (ConversionEdge)
import Model.Pathfinder.Deserialize exposing (DeserializedAggEdge, DeserializedThing)
import Model.Pathfinder.Id as Id exposing (Id)
import Model.Pathfinder.Network exposing (..)
import Model.Pathfinder.Tx as Tx exposing (Tx)
import RecordSetter exposing (..)
import RemoteData exposing (RemoteData(..))
import Set exposing (Set)
import Tuple exposing (first, pair, second)
import Tuple2 exposing (pairTo, swap)
import Update.Pathfinder.Address as Address exposing (txsInsertId)
import Update.Pathfinder.AggEdge as AggEdge
import Update.Pathfinder.ConversionEdge as ConversionEdge
import Update.Pathfinder.Tx as Tx



-- hasConversion : Id -> Network -> Bool
-- hasConversion id network =
--     Dict.member id network.conversions


addConversion : Api.Data.ExternalConversion -> Tx -> Tx -> Network -> Network
addConversion conversion inputTx outputTx network =
    let
        faid =
            inputTx |> Tx.getOutputAddressIds |> List.head

        taid =
            outputTx |> Tx.getInputAddressIds |> List.head

        -- currently we only support conversions between two addresses, and only draw conversion
        -- between the first address of the input and the first address of the output tx
        medge =
            Maybe.map2 pair faid taid
    in
    case medge of
        Just edgeAddressIds ->
            let
                edgeId =
                    ( inputTx |> Tx.getTxIdForTx, outputTx |> Tx.getTxIdForTx )

                c =
                    ConversionEdge.init conversion edgeId edgeAddressIds (inputTx |> Tx.getRawTx) (outputTx |> Tx.getRawTx)
                        |> s_inputAddress (Dict.get (first edgeAddressIds) network.addresses)
                        |> s_outputAddress (Dict.get (second edgeAddressIds) network.addresses)

                edgeMapUpsertFn =
                    Maybe.map (Set.insert edgeId) >> Maybe.withDefault (edgeId |> Set.singleton) >> Just

                conversionsEdgeMap1 =
                    Dict.update (first edgeAddressIds) edgeMapUpsertFn network.conversionsEdgeMap
                        |> Dict.update (second edgeAddressIds) edgeMapUpsertFn
                        |> Dict.update (first edgeId) edgeMapUpsertFn
                        |> Dict.update (second edgeId) edgeMapUpsertFn

                -- the same swap answered again (a leg reloaded, the whole tx
                -- re-asked) must not snap a dragged swap icon back
                keptOffset =
                    Dict.get edgeId network.conversions |> Maybe.andThen .nodeOffset
            in
            { network
                | conversions = Dict.insert edgeId { c | nodeOffset = keptOffset } network.conversions
                , conversionsEdgeMap = conversionsEdgeMap1
            }

        _ ->
            network


{-| Draws a conversion from its row alone (`ConversionEdge.drawsFromRow`):
between the row's payer and payee, keyed by the row, with no leg tx. It shows
once both addresses are on the graph, and goes with either of them.
-}
addRowConversion : Api.Data.ExternalConversion -> Network -> Network
addRowConversion conversion network =
    let
        edge =
            ConversionEdge.initFromRow conversion

        edgeMapUpsertFn =
            Maybe.map (Set.insert edge.id) >> Maybe.withDefault (Set.singleton edge.id) >> Just

        -- the same row answered again must not snap a dragged icon back
        keptOffset =
            Dict.get edge.id network.conversions |> Maybe.andThen .nodeOffset
    in
    { network
        | conversions =
            Dict.insert edge.id
                { edge
                    | inputAddress = Dict.get edge.inputAddressId network.addresses
                    , outputAddress = Dict.get edge.outputAddressId network.addresses
                    , nodeOffset = keptOffset
                }
                network.conversions
        , conversionsEdgeMap =
            network.conversionsEdgeMap
                |> Dict.update edge.inputAddressId edgeMapUpsertFn
                |> Dict.update edge.outputAddressId edgeMapUpsertFn
    }


clearSelection : Network -> Network
clearSelection =
    updateAllAddresses (s_selected False)
        >> updateAllTxs (s_selected False)


nearestMultiple : Float -> Float -> Float
nearestMultiple n multi =
    (round (n / multi) |> toFloat) * multi


coordsToInt : { t | x : Float, y : A.Animation, dx : Float, dy : Float } -> { t | x : Float, y : A.Animation, dx : Float, dy : Float }
coordsToInt item =
    { item
        | x = nearestMultiple (item.x + item.dx) nodeXOffset
        , y = A.static (nearestMultiple (A.getTo item.y + item.dy) nodeYOffset)
        , dx = 0
        , dy = 0
    }


snapToGrid : Network -> Network
snapToGrid =
    updateAllAddresses coordsToInt
        >> updateAllTxs coordsToInt


{-| Configuration for how close nodes can be before they're considered overlapping.
-}
type OverlapDistance
    = Compact -- Uses addressRadius (smaller, tighter spacing)
    | Spacious -- Uses nodeXOffset/nodeYOffset (larger, looser spacing)


{-| Resolve overlapping nodes by pushing them apart, keeping the given nodes fixed.
A fixed node is never moved -- whatever overlaps it moves instead. Two fixed nodes
that overlap each other are stacked (the later one in row order is pushed), since
leaving them on top of each other is never what anyone wants.
-}
resolveOverlapsExcept : OverlapDistance -> Set Id -> Network -> Network
resolveOverlapsExcept distance fixedIds network =
    let
        -- Get the overlap thresholds based on configuration
        ( overlapThresholdX, overlapThresholdY ) =
            case distance of
                Compact ->
                    ( addressRadius, addressRadius )

                Spacious ->
                    ( nodeXOffset, nodeYOffset )

        -- Get all node positions (addresses and transactions)
        getAllNodes : Network -> List { id : Id, x : Float, y : Float, isAddress : Bool }
        getAllNodes net =
            let
                addresses =
                    Dict.toList net.addresses
                        |> List.map (\( id, a ) -> { id = id, x = a.x, y = A.getTo a.y, isAddress = True })

                txs =
                    Dict.toList net.txs
                        |> List.map (\( id, tx ) -> { id = id, x = tx.x, y = A.getTo tx.y, isAddress = False })
            in
            addresses ++ txs

        -- Check if two nodes overlap (too close together)
        nodesOverlap : { a | x : Float, y : Float } -> { b | x : Float, y : Float } -> Bool
        nodesOverlap n1 n2 =
            let
                dx =
                    abs (n1.x - n2.x)

                dy =
                    abs (n1.y - n2.y)
            in
            dx < overlapThresholdX && dy < overlapThresholdY

        -- Push node2 away from node1
        pushApart : { a | x : Float, y : Float } -> { id : Id, x : Float, y : Float, isAddress : Bool } -> { id : Id, x : Float, y : Float, isAddress : Bool }
        pushApart n1 n2 =
            let
                -- dx =
                --     n2.x - n1.x
                dy =
                    n2.y - n1.y

                -- Determine which direction to push (primarily Y direction)
                newY =
                    if dy >= 0 then
                        n1.y + nodeYOffset

                    else
                        n1.y - nodeYOffset
            in
            { n2 | y = newY }

        -- Check if a node is the fixed node
        isFixed : { a | id : Id } -> Bool
        isFixed node =
            Set.member node.id fixedIds

        -- Apply a single pass of collision resolution
        resolvePass : List { id : Id, x : Float, y : Float, isAddress : Bool } -> List { id : Id, x : Float, y : Float, isAddress : Bool }
        resolvePass nodes =
            case nodes of
                [] ->
                    []

                [ single ] ->
                    [ single ]

                first :: rest ->
                    let
                        -- Check first node against all others and push any overlapping nodes
                        ( updatedFirst, resolvedRest ) =
                            List.foldl
                                (\node ( ref, acc ) ->
                                    if nodesOverlap ref node then
                                        -- If node is fixed, push ref instead (unless ref is also fixed)
                                        if isFixed node && not (isFixed ref) then
                                            let
                                                pushed =
                                                    pushApart node ref
                                            in
                                            ( pushed, acc ++ [ node ] )

                                        else
                                            -- node is free, or both are fixed: stack node below ref
                                            let
                                                pushed =
                                                    pushApart ref node
                                            in
                                            ( ref, acc ++ [ pushed ] )

                                    else
                                        ( ref, acc ++ [ node ] )
                                )
                                ( first, [] )
                                rest
                    in
                    updatedFirst :: resolvePass resolvedRest

        -- Apply node position changes to network
        applyChanges : List { id : Id, x : Float, y : Float, isAddress : Bool } -> Network -> Network
        applyChanges nodes net =
            List.foldl
                (\node acc ->
                    if node.isAddress then
                        updateAddress node.id (\a -> { a | y = A.static node.y }) acc

                    else
                        updateTx node.id (\tx -> { tx | y = A.static node.y }) acc
                )
                net
                nodes

        -- Sort nodes by Y then X for consistent processing
        sortedNodes =
            getAllNodes network
                |> List.sortBy (\n -> ( n.y, n.x ))

        resolvedNodes =
            resolvePass sortedNodes
    in
    applyChanges resolvedNodes network


{-| Resolve overlapping nodes by pushing only the specified node away from others.
The opposite of resolveOverlapsExcept - only the node with movingId will be moved,
all other nodes stay fixed.
-}
resolveOverlapsOnly : OverlapDistance -> Id -> Network -> Network
resolveOverlapsOnly distance movingId network =
    let
        -- Get the overlap thresholds based on configuration
        ( overlapThresholdX, overlapThresholdY ) =
            case distance of
                Compact ->
                    ( addressRadius, addressRadius )

                Spacious ->
                    ( nodeXOffset, nodeYOffset )

        -- Get all node positions (addresses and transactions)
        getAllNodes : Network -> List { id : Id, x : Float, y : Float, isAddress : Bool }
        getAllNodes net =
            let
                addresses =
                    Dict.toList net.addresses
                        |> List.map (\( id, a ) -> { id = id, x = a.x, y = A.getTo a.y, isAddress = True })

                txs =
                    Dict.toList net.txs
                        |> List.map (\( id, tx ) -> { id = id, x = tx.x, y = A.getTo tx.y, isAddress = False })
            in
            addresses ++ txs

        -- Check if two nodes overlap (too close together)
        nodesOverlap : { a | x : Float, y : Float } -> { b | x : Float, y : Float } -> Bool
        nodesOverlap n1 n2 =
            let
                dx =
                    abs (n1.x - n2.x)

                dy =
                    abs (n1.y - n2.y)
            in
            dx < overlapThresholdX && dy < overlapThresholdY

        -- Find the moving node
        allNodes =
            getAllNodes network

        maybeMovingNode =
            List.filter (\n -> n.id == movingId) allNodes |> List.head

        otherNodes =
            List.filter (\n -> n.id /= movingId) allNodes

        -- Push the moving node away from a fixed node (always increase Y to avoid oscillation)
        pushMovingNodeAway : { a | x : Float, y : Float } -> { id : Id, x : Float, y : Float, isAddress : Bool } -> { id : Id, x : Float, y : Float, isAddress : Bool }
        pushMovingNodeAway fixedNode movingNode =
            { movingNode | y = fixedNode.y + nodeYOffset }

        -- Maximum iterations to prevent infinite loops
        maxIterations =
            100

        -- Keep pushing the moving node until it doesn't overlap with any other node
        resolveMovingNode : Int -> { id : Id, x : Float, y : Float, isAddress : Bool } -> { id : Id, x : Float, y : Float, isAddress : Bool }
        resolveMovingNode iterations movingNode =
            if iterations <= 0 then
                movingNode

            else
                let
                    overlappingNode =
                        List.filter (nodesOverlap movingNode) otherNodes |> List.head
                in
                case overlappingNode of
                    Just fixedNode ->
                        resolveMovingNode (iterations - 1) (pushMovingNodeAway fixedNode movingNode)

                    Nothing ->
                        movingNode

        -- Apply node position change to network
        applyChange : { id : Id, x : Float, y : Float, isAddress : Bool } -> Network -> Network
        applyChange node net =
            if node.isAddress then
                updateAddress node.id (\a -> { a | y = A.static node.y }) net

            else
                updateTx node.id (\tx -> { tx | y = A.static node.y }) net
    in
    case maybeMovingNode of
        Just movingNode ->
            applyChange (resolveMovingNode maxIterations movingNode) network

        Nothing ->
            network


addAddress : Pathfinder.Config -> Id -> Network -> ( Address, Network )
addAddress pc =
    addAddressWithPosition pc Auto


addAddressWithPosition : Pathfinder.Config -> FindPosition -> Id -> Network -> ( Address, Network )
addAddressWithPosition pc position id model =
    Dict.get id model.addresses
        |> Maybe.map (pairTo model)
        |> Maybe.withDefault
            (let
                things =
                    listTxsForAddressByRaw model id
                        |> List.map Tuple.second

                coords =
                    (case position of
                        Auto ->
                            findAddressCoords id model

                        NextTo ( direction, id_ ) ->
                            Dict.get id_ model.txs
                                |> Maybe.map
                                    (findAddressCoordsNextToTx model direction)
                                |> Maybe.Extra.orElseLazy
                                    (\_ ->
                                        Dict.get id_ model.addresses
                                            |> Maybe.map
                                                (findAddressCoordsNextToAddress direction)
                                    )
                                |> Maybe.Extra.orElseLazy
                                    (\_ ->
                                        findAddressCoords id model
                                    )

                        Fixed x y ->
                            Just { x = x, y = y }

                        AtViewportCenter x y ->
                            -- Use viewport center, but check for existing related nodes first
                            findAddressCoords id model
                                |> Maybe.Extra.orElseLazy
                                    (\_ -> Just { x = x, y = y })

                        Below id_ ->
                            Dict.get id_ model.addresses
                                |> Maybe.map (findAddressCoordsBelowAddress model)
                                |> Maybe.Extra.orElseLazy
                                    (\_ -> findAddressCoords id model)
                    )
                        |> Maybe.withDefault (findFreeCoords model)
                        |> (case position of
                                Below _ ->
                                    -- keep the new address in the anchor's column
                                    identity

                                _ ->
                                    avoidOverlappingEdges things
                           )

                newAddress =
                    Address.init id coords
                        |> s_isStartingPoint (isEmpty model)

                -- When adding at viewport center, don't move other nodes - only the new node should move
                networkBeforeInsert =
                    case position of
                        AtViewportCenter _ _ ->
                            model

                        _ ->
                            freeSpaceAroundCoords coords model

                network =
                    newAddress
                        |> insertAddress pc networkBeforeInsert

                -- Resolve overlaps when adding at viewport center (only move the new node)
                finalNetwork =
                    case position of
                        AtViewportCenter _ _ ->
                            if pc.avoidOverlapingNodes then
                                resolveOverlapsOnly Spacious id network

                            else
                                network

                        _ ->
                            network
             in
             ( newAddress, finalNetwork )
            )


findAddressCoordsNextToAddress : Direction -> Address -> Coords
findAddressCoordsNextToAddress direction address =
    { x = address.x + Direction.signOffsetByDirection direction (nodeXOffset * 2)
    , y = A.getTo address.y
    }


{-| First free slot below the given address in its column: skips the
addresses already stacked directly beneath it, so repeated inserts line up
one below the other instead of piling onto the same spot.
-}
findAddressCoordsBelowAddress : Network -> Address -> Coords
findAddressCoordsBelowAddress model address =
    let
        column =
            model.addresses
                |> Dict.values
                |> List.filter (\a -> a.x > address.x - 1 && a.x < address.x + 1)
                |> List.map (.y >> A.getTo)

        occupied y =
            List.any (\ay -> abs (ay - y) < nodeYOffset / 2) column

        firstFree y =
            if occupied y then
                firstFree (y + nodeYOffset)

            else
                y
    in
    { x = address.x
    , y = firstFree (A.getTo address.y + nodeYOffset)
    }


avoidOverlappingEdges : List { a | x : Float, y : Animation } -> Coords -> Coords
avoidOverlappingEdges things coords =
    let
        sameY =
            -- keep things which are same y-axis as coords
            things
                |> List.filter (\th -> A.getTo th.y |> round |> (==) (round coords.y))
                -- remove things which are direct neighbors of coords. coords.x
                -- is usually derived from a neighbor's x (x +/- nodeXOffset),
                -- and that round trip is not exact in floating point for
                -- off-grid x, so allow for rounding noise.
                |> List.filter (\th -> abs (th.x - coords.x) > nodeXOffset + 0.001)
                |> List.length
    in
    if sameY > 0 then
        { coords | y = coords.y - nodeYOffset }

    else
        coords


toAddresses : Network -> List Id -> List Address
toAddresses model io =
    io
        |> List.filterMap (\a -> Dict.get a model.addresses)


findAddressCoordsNextToTx : Network -> Direction -> Tx -> Coords
findAddressCoordsNextToTx model direction tx =
    let
        ( sibs, x, y ) =
            case ( direction, tx.type_ ) of
                ( Outgoing, Tx.Utxo t ) ->
                    ( t.outputs
                        |> Dict.keys
                    , tx.x
                    , A.getTo tx.y
                    )

                ( Incoming, Tx.Utxo t ) ->
                    ( t.inputs
                        |> Dict.keys
                    , tx.x
                    , A.getTo tx.y
                    )

                ( Outgoing, Tx.Account _ ) ->
                    ( []
                    , tx.x
                    , A.getTo tx.y
                    )

                ( Incoming, Tx.Account _ ) ->
                    ( []
                    , tx.x
                    , A.getTo tx.y
                    )
    in
    { x = x + Direction.signOffsetByDirection direction nodeXOffset
    , y =
        sibs
            |> toAddresses model
            |> getMaxY
            |> Maybe.map ((+) nodeYOffset)
            |> Maybe.withDefault y
    }


freeSpaceAroundCoords : Coords -> Network -> Network
freeSpaceAroundCoords coords model =
    let
        ( above, below ) =
            model.addresses
                |> Dict.values
                |> List.filter
                    (\a -> a.x > coords.x - 1 && a.x < coords.x + 1)
                |> List.partition
                    (\a -> A.getTo a.y < coords.y)

        diff y =
            let
                d =
                    abs (coords.y - y)
                        - nodeYOffset
            in
            if d < 0 then
                Just d

            else
                Nothing

        add d addr =
            let
                y =
                    A.getTo addr.y
            in
            --if A.isDone addr.clock addr.y then
            { addr
                | y =
                    A.animation 0
                        |> A.from y
                        |> A.to (y + d)
                        |> A.duration 500
                , clock = 0
            }

        {- else
           { addr
               | y =
                   A.retarget addr.clock (y + d) addr.y
        -}
        moveThings s subset =
            Maybe.andThen diff
                >> Maybe.map
                    (\d -> List.map (add <| d * s) subset)
                >> Maybe.withDefault []

        movedAddresses =
            (getMaxY above
                |> moveThings 1 above
            )
                ++ (getMinY below
                        |> moveThings -1 below
                   )

        ( txsAbove, txsBelow ) =
            model.txs
                |> Dict.values
                |> List.filterMap
                    (\tx ->
                        if tx.x > coords.x - 1 && tx.x < coords.x + 1 then
                            Just { id = tx.id, x = tx.x, y = tx.y, clock = tx.clock }

                        else
                            Nothing
                    )
                |> List.partition
                    (\a -> A.getTo a.y < coords.y)

        movedTxs =
            (getMaxY txsAbove |> moveThings 1 txsAbove)
                ++ (getMinY txsBelow |> moveThings -1 txsBelow)
    in
    movedAddresses
        |> List.foldl
            (\a -> updateAddress a.id (always a))
            (movedTxs
                |> List.foldl
                    (\t -> updateTx t.id (s_y t.y >> s_clock t.clock))
                    { model
                        | animatedAddresses =
                            movedAddresses
                                |> List.map .id
                                |> Set.fromList
                                |> Set.union model.animatedAddresses
                        , animatedTxs =
                            movedTxs
                                |> List.map .id
                                |> Set.fromList
                                |> Set.union model.animatedTxs
                    }
            )


insertAddress : Pathfinder.Config -> Network -> Address -> Network
insertAddress pc model newAddress =
    let
        ( address, newNetwork ) =
            listTxsForAddress model newAddress.id
                |> List.foldl
                    (\( direction, tx ) ( addr, nw ) ->
                        ( case direction of
                            Incoming ->
                                { addr
                                    | outgoingTxs = txsInsertId tx.id addr.outgoingTxs
                                    , incomingTxs = Address.invalidatePrefetched addr.incomingTxs
                                }

                            Outgoing ->
                                { addr
                                    | incomingTxs = txsInsertId tx.id addr.incomingTxs
                                    , outgoingTxs = Address.invalidatePrefetched addr.outgoingTxs
                                }
                        , setAddressInTx pc tx.id direction newAddress nw
                        )
                    )
                    ( newAddress
                    , setAddressInAggEdges newAddress model
                        |> setAddressInConversions newAddress
                    )

        animAddress =
            if hasAnimations model then
                { address | opacity = opacityAnimation }

            else
                address
    in
    { newNetwork
        | addresses = Dict.insert newAddress.id animAddress model.addresses
        , animatedAddresses = Set.insert newAddress.id model.animatedAddresses
    }


setAddressInAggEdges : Address -> Network -> Network
setAddressInAggEdges address network =
    updateAggEdgesById address.id (AggEdge.setAddress (Just address)) network


setAddressInConversions : Address -> Network -> Network
setAddressInConversions address network =
    updateConversionsById address.id (ConversionEdge.setAddress (Just address)) network


updateAggEdgesById : Id -> (AggEdge -> AggEdge) -> Network -> Network
updateAggEdgesById id update network =
    Dict.get id network.addressAggEdgeMap
        |> Maybe.map
            (Set.foldl
                (\edgeId -> Dict.update edgeId (Maybe.map update))
                network.aggEdges
            )
        |> Maybe.map (flip s_aggEdges network)
        |> Maybe.withDefault network


trySetHoverConversionLoop : Id -> Bool -> Network -> Network
trySetHoverConversionLoop tId isHovered network =
    let
        conversion =
            Dict.get tId network.conversionsEdgeMap
                |> Maybe.map (\x -> x |> Set.toList |> List.filterMap (flip Dict.get network.conversions))
                |> Maybe.withDefault []
                |> List.head
    in
    case conversion of
        Just conv ->
            updateConversionEdge conv.id (s_hovered isHovered) network
                |> (\nw ->
                        conv.legTxs
                            |> Maybe.map
                                (\legs ->
                                    nw
                                        |> updateTx (legs.input |> Tx.getTxId) (s_hovered isHovered)
                                        |> updateTx (legs.output |> Tx.getTxId) (s_hovered isHovered)
                                )
                            |> Maybe.withDefault nw
                   )

        Nothing ->
            network


updateConversionsById : Id -> (ConversionEdge -> ConversionEdge) -> Network -> Network
updateConversionsById id update network =
    Dict.get id network.conversionsEdgeMap
        |> Maybe.map
            (Set.foldl
                (\conversionId -> Dict.update conversionId (Maybe.map update))
                network.conversions
            )
        |> Maybe.map (flip s_conversions network)
        |> Maybe.withDefault network


updateAggEdge : ( Id, Id ) -> (AggEdge -> AggEdge) -> Network -> Network
updateAggEdge id upd network =
    { network
        | aggEdges = Dict.update id (Maybe.map upd) network.aggEdges
    }


updateConversionEdge : ( Id, Id ) -> (ConversionEdge -> ConversionEdge) -> Network -> Network
updateConversionEdge id upd network =
    { network
        | conversions = Dict.update id (Maybe.map upd) network.conversions
    }


deleteAggEdge : ( Id, Id ) -> Network -> Network
deleteAggEdge aggEdgeId network =
    { network
        | aggEdges = Dict.remove aggEdgeId network.aggEdges
        , fetchedEdges =
            Set.remove aggEdgeId network.fetchedEdges
                |> Set.remove (swap aggEdgeId)
        , addressAggEdgeMap = deleteFromAggEdgeMap aggEdgeId network.addressAggEdgeMap
    }


deleteConversionEdge : ( Id, Id ) -> Network -> Network
deleteConversionEdge convEdgeId network =
    { network
        | conversions = Dict.remove convEdgeId network.conversions
        , fetchedEdges =
            Set.remove convEdgeId network.fetchedEdges
                |> Set.remove (swap convEdgeId)
        , addressAggEdgeMap = deleteFromAggEdgeMap convEdgeId network.addressAggEdgeMap
    }


deleteFromAggEdgeMap : ( Id, Id ) -> Dict Id (Set ( Id, Id )) -> Dict Id (Set ( Id, Id ))
deleteFromAggEdgeMap ( a, b ) map =
    [ a, b ]
        |> List.foldl
            (\id ->
                Dict.update id
                    (Maybe.andThen
                        (\set ->
                            let
                                newSet =
                                    Set.remove ( a, b ) set
                            in
                            if Set.isEmpty newSet then
                                Nothing

                            else
                                Just newSet
                        )
                    )
            )
            map


rupsertAggEdge : Pathfinder.Config -> ( Id, Id ) -> (AggEdge -> AggEdge) -> Network -> Network
rupsertAggEdge _ (( a, b ) as id) upd network =
    let
        aggEdges =
            Maybe.map
                (\edge ->
                    let
                        newEdge =
                            upd edge
                    in
                    if newEdge.a2b == Success Nothing && newEdge.b2a == Success Nothing then
                        -- delete the edge if both relations are empty
                        Nothing

                    else
                        Just newEdge
                )
                >> Maybe.withDefault
                    (AggEdge.init a b
                        |> AggEdge.setAddress (Dict.get a network.addresses)
                        |> AggEdge.setAddress (Dict.get b network.addresses)
                        |> upd
                        |> Just
                    )
                >> Just
                >> Maybe.Extra.join
                |> flip (Dict.update id) network.aggEdges
    in
    { network
        | aggEdges = aggEdges
        , addressAggEdgeMap =
            if Dict.member id aggEdges then
                updateAddressAggEdgeMap id network.addressAggEdgeMap

            else
                deleteFromAggEdgeMap id network.addressAggEdgeMap
    }


opacityAnimation : Animation
opacityAnimation =
    A.animation 0
        |> A.from 0
        |> A.to 1
        |> A.duration 500


updateAddress : Id -> (Address -> Address) -> Network -> Network
updateAddress id update model =
    listTxsForAddress model id
        |> List.foldl
            (\( direction, tx ) ->
                updateTx tx.id
                    (case tx.type_ of
                        Tx.Utxo _ ->
                            Tx.updateUtxo (Tx.updateUtxoIo direction id (Tx.updateAddress update))

                        Tx.Account _ ->
                            Tx.updateAccount (Tx.updateAccountAddress direction id update)
                    )
            )
            { model
                | addresses = Dict.update id (Maybe.map update) model.addresses
            }
        |> updateAggEdgesById id (AggEdge.updateAddress id update)
        |> updateConversionsById id (ConversionEdge.updateAddress id update)


updateAllAddresses : (Address -> Address) -> Network -> Network
updateAllAddresses upd model =
    model.addresses |> Dict.foldl (\id _ -> updateAddress id upd) model


{-| The other nodes on the graph that are the address `id` on another chain:
those either side lists in its `networks` (filled from the related-addresses
lookup, e.g. a TRON address derived from the same key as an eth one), and,
before that lookup has answered, the same `0x` address on another EVM chain.
-}
crosschainSiblingIds : Id -> Network -> List Id
crosschainSiblingIds id model =
    case Dict.get id model.addresses of
        Nothing ->
            []

        Just hovered ->
            let
                lists owner other =
                    Dict.get (Id.network other) owner.networks
                        |> Maybe.map (Set.member (Id.id other))
                        |> Maybe.withDefault False

                sameEvmAddress a b =
                    let
                        evm x =
                            String.startsWith "0x" (String.toLower x)
                    in
                    evm a && evm b && String.toLower a == String.toLower b

                isSibling other =
                    Id.network other.id
                        /= Id.network id
                        && (lists hovered other.id
                                || lists other id
                                || sameEvmAddress (Id.id id) (Id.id other.id)
                           )
            in
            model.addresses
                |> Dict.values
                |> List.filter isSibling
                |> List.map .id


{-| Marks the cross-chain siblings of the hovered address `id`.
-}
setCrosschainSiblingsHovered : Id -> Network -> Network
setCrosschainSiblingsHovered id model =
    crosschainSiblingIds id model
        |> List.foldl (\sibling -> updateAddress sibling (s_crosschainSiblingHovered True)) model


{-| Clears every cross-chain sibling mark; only the marked nodes change, so the
others keep their memoized rendering.
-}
clearCrosschainSiblingsHovered : Network -> Network
clearCrosschainSiblingsHovered model =
    model.addresses
        |> Dict.values
        |> List.filter .crosschainSiblingHovered
        |> List.foldl (\a -> updateAddress a.id (s_crosschainSiblingHovered False)) model


updateAddressesByClusterId : Id -> (Address -> Address) -> Network -> Network
updateAddressesByClusterId id update model =
    let
        toUpdate =
            getAddressIdsInCluster
                id
                model

        agg ida n =
            updateAddress ida update n
    in
    toUpdate |> List.foldl agg model


updateTx : Id -> (Tx -> Tx) -> Network -> Network
updateTx id update model =
    Dict.get id model.txs
        |> Maybe.map
            (\tx ->
                let
                    newTx =
                        update tx
                in
                { model
                    | txs = Dict.insert id newTx model.txs
                }
            )
        |> Maybe.withDefault model


{-| Set the hover state of a tx together with its siblings: the other txs on
the graph that belong to the same base transaction. An account tx and the
internal/token transfers it triggers (`<hash>`, `<hash>_I660`, `<hash>_T3`)
are separate edges, but hovering one of them highlights all of them. Only the
hover is shared; each one stays independently selectable.
-}
setTxHovered : Id -> Bool -> Network -> Network
setTxHovered id isHovered network =
    case Dict.get id network.txs of
        Nothing ->
            network

        Just tx ->
            let
                baseHash =
                    Tx.getRawBaseTxHashForTx tx

                isSibling sid sibling =
                    Id.network sid
                        == Id.network id
                        && Tx.getRawBaseTxHashForTx sibling
                        == baseHash
            in
            { network
                | txs =
                    Dict.map
                        (\sid t ->
                            if sid == id || isSibling sid t then
                                { t | hovered = isHovered }

                            else
                                t
                        )
                        network.txs
            }


updateAllTxs : (Tx -> Tx) -> Network -> Network
updateAllTxs upd model =
    model.txs |> Dict.foldl (\id _ -> updateTx id upd) model


getYForPathFromX : Network -> { t | isOutgoing : Bool } -> Float -> Float -> Float
getYForPathFromX model config xBasis yDefault =
    let
        coords item =
            { x = item.x, y = item.y |> A.getTo }

        allCoords =
            ((model.addresses |> Dict.values |> List.map coords)
                ++ (model.txs |> Dict.values |> List.map coords)
            )
                |> List.filter
                    (\c ->
                        if config.isOutgoing then
                            c.x > xBasis

                        else
                            c.x < xBasis
                    )
    in
    allCoords |> List.map .y |> List.maximum |> Maybe.map ((+) nodeYOffset) |> Maybe.withDefault yDefault


findFreeCoords : Network -> Coords
findFreeCoords model =
    { x = 0
    , y =
        model.addresses
            |> Dict.values
            |> getMinY
            |> Maybe.map ((+) nodeYOffset)
            |> Maybe.withDefault
                (model.txs
                    |> Dict.values
                    -- |> List.filterMap Tx.getUtxoTx
                    |> getMinY
                    |> Maybe.withDefault 0
                )
    }


getMaxY : List { a | y : Animation } -> Maybe Float
getMaxY =
    List.map (.y >> A.getTo)
        >> List.maximum


getMinY : List { a | y : Animation } -> Maybe Float
getMinY =
    List.map (.y >> A.getTo)
        >> List.minimum


findAddressCoords : Id -> Network -> Maybe Coords
findAddressCoords id network =
    -- Dedupe by tx.id: a self-loop tx shows up twice in listTxsForAddress
    -- (once per direction), but for positioning we want one entry per tx.
    listTxsForAddress network id
        |> uniqueByTxId
        |> NList.fromList
        |> Maybe.andThen
            (\list ->
                if NList.length list == 1 then
                    NList.head list
                        |> uncurry (findAddressCoordsNextToTx network)
                        |> Just

                else
                    list
                        |> NList.foldl
                            (\( _, tx ) lst ->
                                Tx.getCoords tx
                                    |> Maybe.map (\t -> t :: lst)
                                    |> Maybe.withDefault lst
                            )
                            []
                        |> NList.fromList
                        |> Maybe.map Coords.avg
            )


uniqueByTxId : List ( Direction, Tx ) -> List ( Direction, Tx )
uniqueByTxId =
    List.foldr
        (\(( _, tx ) as entry) ( seen, acc ) ->
            if Set.member tx.id seen then
                ( seen, acc )

            else
                ( Set.insert tx.id seen, entry :: acc )
        )
        ( Set.empty, [] )
        >> Tuple.second


addTx : Pathfinder.Config -> Api.Data.Tx -> Network -> ( Tx, Network )
addTx pc =
    addTxWithPosition pc Auto


addTxWithPosition : Pathfinder.Config -> FindPosition -> Api.Data.Tx -> Network -> ( Tx, Network )
addTxWithPosition pc position tx network =
    let
        id =
            Tx.getTxId tx
    in
    Dict.get id network.txs
        |> Maybe.map (pairTo network)
        |> Maybe.Extra.withDefaultLazy
            (\_ ->
                case tx of
                    Api.Data.TxTxAccount t ->
                        let
                            fromId =
                                Id.init t.currency t.fromAddress

                            toId =
                                Id.init t.currency t.toAddress

                            things =
                                [ Dict.get toId network.addresses
                                , Dict.get fromId network.addresses
                                ]
                                    |> List.filterMap identity

                            coords =
                                case position of
                                    Auto ->
                                        avoidOverlappingEdges things <| findAccountTxCoords network t

                                    Below _ ->
                                        avoidOverlappingEdges things <| findAccountTxCoords network t

                                    NextTo ( direction, id_ ) ->
                                        avoidOverlappingEdges things <|
                                            (Dict.get id_ network.addresses
                                                |> Maybe.map
                                                    (findTxCoordsNextToAddress network direction)
                                                |> Maybe.Extra.withDefaultLazy
                                                    (\_ ->
                                                        findAccountTxCoords network t
                                                    )
                                            )

                                    Fixed x y ->
                                        { x = x, y = y }

                                    AtViewportCenter x y ->
                                        -- Use viewport center if no related addresses found
                                        let
                                            autoCoords =
                                                findAccountTxCoords network t
                                        in
                                        if autoCoords == findFreeCoords network then
                                            avoidOverlappingEdges things { x = x, y = y }

                                        else
                                            avoidOverlappingEdges things autoCoords

                            -- When adding at viewport center, don't move other nodes - only the new node should move
                            newNetwork =
                                case position of
                                    AtViewportCenter _ _ ->
                                        network

                                    _ ->
                                        freeSpaceAroundCoords coords network

                            ( resultTx, resultNet ) =
                                Tx.fromTxAccountData network.txsIndex t coords
                                    |> s_isStartingPoint (isEmpty network)
                                    |> insertTx pc
                                        { newNetwork
                                            | animatedTxs = Set.insert id newNetwork.animatedTxs
                                        }

                            -- Resolve overlaps when adding at viewport center (only move the new node)
                            finalNetwork =
                                case position of
                                    AtViewportCenter _ _ ->
                                        if pc.avoidOverlapingNodes then
                                            resolveOverlapsOnly Spacious id resultNet

                                        else
                                            resultNet

                                    _ ->
                                        resultNet
                        in
                        ( resultTx, finalNetwork )

                    Api.Data.TxTxUtxo t ->
                        let
                            things =
                                listInOutputsOfApiTxUtxo network t
                                    |> List.map second

                            coords =
                                case position of
                                    Auto ->
                                        avoidOverlappingEdges things <| findUtxoTxCoords network t

                                    Below _ ->
                                        avoidOverlappingEdges things <| findUtxoTxCoords network t

                                    NextTo ( direction, id_ ) ->
                                        avoidOverlappingEdges things <|
                                            (Dict.get id_ network.addresses
                                                |> Maybe.map
                                                    (findTxCoordsNextToAddress network direction)
                                                |> Maybe.Extra.withDefaultLazy
                                                    (\_ ->
                                                        findUtxoTxCoords network t
                                                    )
                                            )

                                    Fixed x y ->
                                        { x = x, y = y }

                                    AtViewportCenter x y ->
                                        -- Use viewport center if no related addresses found
                                        let
                                            autoCoords =
                                                findUtxoTxCoords network t
                                        in
                                        if autoCoords == findFreeCoords network then
                                            avoidOverlappingEdges things { x = x, y = y }

                                        else
                                            avoidOverlappingEdges things autoCoords

                            -- When adding at viewport center, don't move other nodes - only the new node should move
                            newNetwork =
                                case position of
                                    AtViewportCenter _ _ ->
                                        network

                                    _ ->
                                        freeSpaceAroundCoords coords network

                            ( resultTx, resultNet ) =
                                Tx.fromTxUtxoData network.txsIndex t coords
                                    |> (\tx_i ->
                                            if hasAnimations newNetwork then
                                                tx_i

                                            else
                                                { tx_i
                                                    | opacity = opacityAnimation
                                                    , clock = 0
                                                }
                                       )
                                    |> s_isStartingPoint (isEmpty network)
                                    |> insertTx pc
                                        { newNetwork
                                            | animatedTxs = Set.insert id newNetwork.animatedTxs
                                        }

                            -- Resolve overlaps when adding at viewport center (only move the new node)
                            finalNetwork =
                                case position of
                                    AtViewportCenter _ _ ->
                                        if pc.avoidOverlapingNodes then
                                            resolveOverlapsOnly Spacious id resultNet

                                        else
                                            resultNet

                                    _ ->
                                        resultNet
                        in
                        ( resultTx, finalNetwork )
            )


insertTx : Pathfinder.Config -> Network -> Tx -> ( Tx, Network )
insertTx pc network tx =
    let
        nw =
            Tx.getOutputAddressIds tx
                |> List.filterMap (flip Dict.get network.addresses)
                |> List.foldl (setAddressInTx pc tx.id Outgoing)
                    (Tx.getInputAddressIds tx
                        |> List.filterMap (flip Dict.get network.addresses)
                        |> List.foldl (setAddressInTx pc tx.id Incoming)
                            { network
                                | txs = Dict.insert tx.id tx network.txs
                                , txsIndex = max tx.index network.txsIndex
                            }
                    )

        upd dir addr =
            let
                ( get, set ) =
                    case dir of
                        Outgoing ->
                            ( .incomingTxs, s_incomingTxs )

                        Incoming ->
                            ( .outgoingTxs, s_outgoingTxs )

                ( getOpposite, setOpposite ) =
                    case dir of
                        Outgoing ->
                            ( .outgoingTxs, s_outgoingTxs )

                        Incoming ->
                            ( .incomingTxs, s_incomingTxs )
            in
            if Set.member tx.id <| txsToSet <| get addr then
                addr

            else
                set (get addr |> txsInsertId tx.id) addr
                    |> (\a -> setOpposite (Address.invalidatePrefetched (getOpposite a)) a)
    in
    Dict.get tx.id nw.txs
        |> Maybe.map
            (\newTx ->
                Tx.listAddressesForTx newTx
                    |> List.foldl
                        (\( dir, a ) -> updateAddress a.id (upd dir))
                        nw
                    |> pair newTx
            )
        |> Maybe.withDefault ( tx, network )


setAddressInTx : Pathfinder.Config -> Id -> Direction -> Address -> Network -> Network
setAddressInTx pc txId dir address network =
    let
        nw =
            updateTx txId
                (Tx.setAddressInTx dir address)
                network
    in
    Dict.get txId nw.txs
        |> Maybe.map
            (\newTx -> insertTxInAggEdges pc newTx nw)
        |> Maybe.withDefault nw


makeTxAddressesCrossproduct : ( List Address, List Address ) -> List ( Address, Address )
makeTxAddressesCrossproduct ( inputs, outputs ) =
    List.foldl (\input cp -> List.map (pair input) outputs ++ cp) [] inputs


insertTxInAggEdges : Pathfinder.Config -> Tx -> Network -> Network
insertTxInAggEdges _ tx network =
    Tx.listSeparatedAddressesForTx tx
        |> makeTxAddressesCrossproduct
        |> List.foldl
            (\( input, output ) nw ->
                let
                    edgeId =
                        AggEdge.initId input.id output.id
                in
                { nw
                    | aggEdges =
                        Dict.update edgeId
                            (Maybe.map
                                (\a ->
                                    { a
                                        | txs = Set.insert tx.id a.txs
                                    }
                                )
                                >> Maybe.withDefault
                                    (AggEdge.init input.id output.id
                                        |> AggEdge.setAddress (Just input)
                                        |> AggEdge.setAddress (Just output)
                                        |> s_txs (Set.singleton tx.id)
                                    )
                                >> Just
                            )
                            nw.aggEdges
                    , addressAggEdgeMap =
                        updateAddressAggEdgeMap edgeId nw.addressAggEdgeMap
                            |> updateAddressAggEdgeMap edgeId
                }
            )
            network


listInOutputsOfApiTxUtxo : Network -> Api.Data.TxUtxo -> List ( Direction, Address )
listInOutputsOfApiTxUtxo network tx =
    let
        toSet =
            Maybe.withDefault []
                >> List.concatMap .address
                >> Set.fromList

        normalizeAddresses direction =
            Set.toList
                >> List.filterMap
                    (\a ->
                        Dict.get (Id.init tx.currency a) network.addresses
                    )
                >> List.map (pair direction)

        inputSet =
            tx.inputs
                |> toSet

        outputSet =
            tx.outputs
                |> toSet
                |> Set.filter
                    (\o -> Set.member o inputSet |> not)
    in
    normalizeAddresses Outgoing inputSet
        ++ normalizeAddresses Incoming outputSet


findAccountTxCoords : Network -> Api.Data.TxAccount -> Coords
findAccountTxCoords network tx =
    let
        fromId =
            Id.init tx.network tx.fromAddress

        toId =
            Id.init tx.network tx.toAddress
    in
    [ Dict.get toId network.addresses
        |> Maybe.map (Tuple.pair Direction.Incoming)
    , Dict.get fromId network.addresses
        |> Maybe.map (Tuple.pair Direction.Outgoing)
    ]
        |> List.filterMap identity
        |> findTxCoordsInternal network


findTxCoordsInternal : Network -> List ( Direction, Address ) -> Coords
findTxCoordsInternal network =
    NList.fromList
        >> Maybe.map
            (\list ->
                if NList.length list == 1 then
                    NList.head list
                        |> uncurry (findTxCoordsNextToAddress network)

                else
                    list
                        |> NList.map
                            (\( _, address ) ->
                                Coords address.x <| A.getTo address.y
                            )
                        |> Coords.avg
            )
        >> Maybe.withDefault (findFreeCoords network)


findUtxoTxCoords : Network -> Api.Data.TxUtxo -> Coords
findUtxoTxCoords network tx =
    findTxCoordsInternal network (listInOutputsOfApiTxUtxo network tx)


findTxCoordsNextToAddress : Network -> Direction -> Address -> Coords
findTxCoordsNextToAddress model direction address =
    let
        toSiblings io =
            io
                |> Set.toList
                |> List.filterMap
                    (flip Dict.get model.txs
                        >> Maybe.map
                            (\tx ->
                                (case direction of
                                    Outgoing ->
                                        Tx.getOutputs tx

                                    Incoming ->
                                        Tx.getInputs tx
                                )
                                    |> toAddresses model
                            )
                    )
                |> List.concat

        siblings =
            case direction of
                Outgoing ->
                    txsToSet address.outgoingTxs
                        |> toSiblings

                Incoming ->
                    txsToSet address.incomingTxs
                        |> toSiblings
    in
    { x = address.x + Direction.signOffsetByDirection direction nodeXOffset
    , y =
        getMaxY siblings
            |> Maybe.map ((+) nodeYOffset)
            |> Maybe.withDefault (A.getTo address.y)
    }


animateAddresses : Float -> Network -> Network
animateAddresses delta model =
    model.animatedAddresses
        |> Set.foldl
            (\id network ->
                Dict.get id network.addresses
                    |> Maybe.map
                        (\addr ->
                            let
                                clock =
                                    addr.clock + delta

                                newAddr =
                                    { addr
                                        | clock = clock
                                        , opacity =
                                            if A.isDone clock addr.opacity then
                                                A.static 1

                                            else
                                                addr.opacity
                                    }
                            in
                            { network
                                | animatedAddresses =
                                    if A.isDone clock addr.y && A.isDone clock addr.opacity then
                                        Set.remove id network.animatedAddresses

                                    else
                                        network.animatedAddresses
                            }
                                |> updateAddress id (always newAddr)
                        )
                    |> Maybe.Extra.withDefaultLazy
                        -- self-healing: an id whose address no longer exists can
                        -- never satisfy the isDone check below, so evict it here
                        -- instead of animating a ghost at 60fps forever
                        (\_ -> { network | animatedAddresses = Set.remove id network.animatedAddresses })
            )
            model


animateTxs : Float -> Network -> Network
animateTxs delta model =
    model.animatedTxs
        |> Set.foldl
            (\id network ->
                Dict.get id network.txs
                    |> Maybe.map
                        (\tx ->
                            let
                                clock =
                                    tx.clock + delta
                            in
                            { network
                                | animatedTxs =
                                    if A.isDone clock tx.y && A.isDone clock tx.opacity then
                                        Set.remove id network.animatedTxs

                                    else
                                        network.animatedTxs
                            }
                                |> updateTx id
                                    (always
                                        { tx
                                            | clock = clock
                                            , opacity =
                                                if A.isDone clock tx.opacity then
                                                    A.static 1

                                                else
                                                    tx.opacity
                                        }
                                    )
                        )
                    |> Maybe.Extra.withDefaultLazy
                        -- self-healing, see animateAddresses
                        (\_ -> { network | animatedTxs = Set.remove id network.animatedTxs })
            )
            model


deleteAddress : Id -> Network -> Network
deleteAddress id network =
    Dict.get id network.addresses
        |> Maybe.map
            (\_ ->
                listTxsForAddress network id
                    |> List.foldl
                        (\( direction, tx ) ->
                            updateTx tx.id
                                (case tx.type_ of
                                    Tx.Utxo _ ->
                                        Tx.updateUtxo (Tx.updateUtxoIo direction id Tx.unsetAddress)

                                    Tx.Account _ ->
                                        Tx.unsetAccountAddress direction
                                            |> Tx.updateAccount
                                )
                        )
                        { network
                            | addresses = Dict.remove id network.addresses

                            -- also drop it from the animation set: the only other
                            -- removal (in animateAddresses) sits behind a Dict.get
                            -- that fails once the address is gone, so a stale id
                            -- would keep the onAnimationFrameDelta subscription
                            -- (and a 60fps full re-render) alive forever
                            , animatedAddresses = Set.remove id network.animatedAddresses
                        }
                    |> (\nw ->
                            Dict.get id nw.addressAggEdgeMap
                                |> Maybe.map
                                    (Set.foldl deleteAggEdge nw)
                                |> Maybe.withDefault nw
                       )
                    |> (\nw ->
                            Dict.get id nw.conversionsEdgeMap
                                |> Maybe.map
                                    (Set.foldl deleteConversionEdge nw)
                                |> Maybe.withDefault nw
                       )
            )
        |> Maybe.withDefault network


deleteTx : Id -> Network -> Network
deleteTx id network =
    Dict.get id network.txs
        |> Maybe.map
            (\tx ->
                let
                    ( inputs, outputs ) =
                        Tx.listSeparatedAddressesForTx tx

                    cp =
                        makeTxAddressesCrossproduct ( inputs, outputs )

                    network2 =
                        inputs
                            ++ outputs
                            |> List.foldl
                                (\a ->
                                    updateAddress a.id (Address.removeTx tx.id)
                                )
                                network
                in
                cp
                    |> List.foldl
                        (\( input, output ) ->
                            let
                                edgeId =
                                    AggEdge.initId input.id output.id
                            in
                            updateAggEdge edgeId
                                (\edge ->
                                    { edge
                                        | txs = Set.remove id edge.txs
                                    }
                                )
                        )
                        { network2
                            | txs = Dict.remove id network2.txs

                            -- see deleteAddress: a deleted tx must leave
                            -- animatedTxs too, or the rAF subscription never ends
                            , animatedTxs = Set.remove id network2.animatedTxs
                        }
            )
        |> Maybe.withDefault network


ingestTxs : Pathfinder.Config -> Network -> List DeserializedThing -> List ( String, Api.Data.Tx ) -> Network
ingestTxs pc network things txs =
    let
        thingsDict =
            things
                |> List.map (\th -> ( th.id, th ))
                |> Dict.fromList

        toUtxo tx th =
            Tx.fromTxUtxoData
                th.index
                tx
                { x = th.x
                , y = th.y
                }
                |> s_isStartingPoint th.isStartingPoint

        toAccount tx th =
            Tx.fromTxAccountData
                th.index
                tx
                { x = th.x
                , y = th.y
                }
                |> s_isStartingPoint th.isStartingPoint
    in
    txs
        |> List.foldl
            (\( requestTxHash, tx ) nw ->
                -- Use the request tx_hash to find the thing with matching ID
                (case tx of
                    Api.Data.TxTxUtxo t ->
                        Dict.get (Id.init t.currency requestTxHash) thingsDict
                            |> Maybe.map (toUtxo t)

                    Api.Data.TxTxAccount t ->
                        Dict.get (Id.init t.network requestTxHash) thingsDict
                            |> Maybe.map (toAccount t)
                )
                    |> Maybe.map (insertTx pc nw >> second)
                    |> Maybe.withDefault nw
            )
            network


ingestAddresses : Pathfinder.Config -> Network -> List DeserializedThing -> Network
ingestAddresses pc network things =
    List.foldl
        (\th nw ->
            Address.init
                th.id
                { x = th.x
                , y = th.y
                }
                |> s_isStartingPoint th.isStartingPoint
                |> insertAddress pc nw
        )
        network
        things


ingestAggEdges : Pathfinder.Config -> List DeserializedAggEdge -> Network -> Network
ingestAggEdges pc aggEdges network =
    aggEdges
        |> List.foldl
            (\{ a, b, txs, labelOffset } ->
                (s_txs txs >> s_labelOffset labelOffset)
                    |> rupsertAggEdge pc (AggEdge.initId a b)
            )
            network


deleteDanglingAddresses : Network -> List Address -> Network
deleteDanglingAddresses =
    List.foldl
        (\address nw ->
            if Set.isEmpty (txsToSet address.incomingTxs) && Set.isEmpty (txsToSet address.outgoingTxs) then
                deleteAddress address.id nw

            else
                nw
        )


upsertAggEdgeData : Pathfinder.Config -> Id -> Direction -> Api.Data.NeighborAddress -> Network -> Network
upsertAggEdgeData _ id dir neighbor model =
    let
        nid =
            Id.init neighbor.address.currency neighbor.address.address

        aggEdgeId =
            AggEdge.initId id nid

        aggEdge =
            Dict.get aggEdgeId model.aggEdges
                |> Maybe.Extra.withDefaultLazy
                    (\_ ->
                        AggEdge.init id nid
                            |> AggEdge.setAddress (Dict.get id model.addresses)
                            |> AggEdge.setAddress (Dict.get nid model.addresses)
                    )
                |> AggEdge.setRelationData id dir (Success (Just neighbor))
    in
    { model
        | aggEdges =
            Dict.insert aggEdgeId aggEdge model.aggEdges
        , addressAggEdgeMap = updateAddressAggEdgeMap aggEdgeId model.addressAggEdgeMap
    }


updateAddressAggEdgeMap : ( Id, Id ) -> Dict Id (Set ( Id, Id )) -> Dict Id (Set ( Id, Id ))
updateAddressAggEdgeMap id =
    let
        updMap =
            Maybe.map (Set.insert id)
                >> Maybe.withDefault (Set.singleton id)
                >> Just
    in
    Dict.update (first id) updMap
        >> Dict.update (second id) updMap


{-|

    Returns the missing directions of the aggedge

-}
aggEdgeNeedsData : Id -> Id -> Network -> ( Bool, Bool )
aggEdgeNeedsData a b network =
    ( Set.member ( a, b ) network.fetchedEdges |> not
    , Set.member ( b, a ) network.fetchedEdges |> not
    )


insertFetchedEdge : Direction -> Id -> Id -> Network -> Network
insertFetchedEdge dir id nid network =
    let
        pairByDir =
            case dir of
                Outgoing ->
                    ( id, nid )

                Incoming ->
                    ( nid, id )
    in
    { network | fetchedEdges = Set.insert pairByDir network.fetchedEdges }
