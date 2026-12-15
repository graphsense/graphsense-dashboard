module Model.Pathfinder.GraphFilter exposing
    ( Model, TimeMode(..), Period, Config, Result, Bucket, Inputs
    , init, isActive, activeCount, emptyResult
    , apply, inputs, txFiatValue, assetsOnGraph, countBelowLimit
    , dayBounds, fromDateString, toDateString, activity
    , StripDrag, StripGeometry, StripPoint, stripClickClears, stripPointAt
    )

{-| On-graph filters of the Pathfinder: hide transfers by value (fiat), time
and asset, and the addresses left without a visible transfer.

This module is pure: `apply` turns the filter settings and the network into
the sets the view needs. It is view state, so it is neither part of the undo
history nor saved in `.gs` files.

Rules:

  - A transaction passes when its asset, value and time all pass. The asset
    of a swap leg also passes when the other leg's asset passes, so a swap
    never breaks the trail.
  - A transaction without a fiat value in the chosen currency is never hidden
    by the value filter: what we cannot price, we do not drop.
  - The value of a UTXO transaction is its largest output shown on the
    graph (an output whose address is on the graph; design review 2026-11-27). With no
    output shown, it is the sum of the inputs shown; with neither, the total
    output.
  - An address is hidden when it has transfers on the graph but none of them
    is visible. Starting points are kept instead (`greyedAddresses`: drawn
    normally, dimmed in grey mode). Annotated addresses are filtered like any
    other (design review 2026-12-10). Addresses without any transfer on the
    graph are never touched.
  - In the aggregated tracing mode, an edge passes on its total fiat value and
    its assets; the time filter does not apply (edge totals have no time).

@docs Model, TimeMode, Period, Config, Result, Bucket, Inputs
@docs init, isActive, activeCount, emptyResult
@docs apply, inputs, txFiatValue, assetsOnGraph, countBelowLimit
@docs dayBounds, fromDateString, toDateString, activity

-}

import Api.Data
import Config.Pathfinder exposing (TracingMode(..))
import Date
import Dict exposing (Dict)
import Maybe.Extra
import Model.Locale as Locale
import Model.Pathfinder.AggEdge exposing (AggEdge)
import Model.Pathfinder.Id as Id exposing (Id)
import Model.Pathfinder.Network exposing (Network)
import Model.Pathfinder.Tx as Tx exposing (Tx, TxType(..))
import RemoteData
import Set exposing (Set)
import Time exposing (Posix)
import Time.Extra


{-| Inclusive on both ends.
-}
type alias Period =
    { from : Posix
    , until : Posix
    }


type alias Model =
    { hideTiny : Bool

    -- in the user's fiat currency; kept while `hideTiny` is off
    , limit : Float
    , timeMode : TimeMode
    , period : Maybe Period

    -- excluded rather than included, so assets added later show up
    , excludedAssets : Set String
    , showHiddenGrey : Bool

    -- the limit editor in the popover is open; not a filter
    , editingLimit : Bool

    -- a press or drag on the activity strip; the time filter changes
    -- only on release; not a filter
    , stripDrag : Maybe StripDrag

    -- the bar a click on the strip would pick, outlined; not a filter
    , stripHover : Maybe Period

    -- the slot or fold under the pointer: over a fold only the fold's
    -- tooltip shows (Adva, round 02); not a filter
    , stripHoverSlot : Maybe Period

    -- clicks on the last shown asset chip, which stays on: the chip
    -- shakes and a hint shows until the next chip click (Adva, round
    -- 02); 0 = no hint; not a filter
    , lastAssetNudge : Int
    }


{-| A point on the activity strip, from the half of a slot (a day, or a week
or month on long cases) or of a fold the pointer is on:

  - `nearest`: the bar a click picks (only bars, never an empty slot, can
    be clicked; Adva, 2026-12-01); none on a fold
  - `edge`: the slot edge nearest to the pointer, where a drag snaps to;
    a fold has only its two sides (design notes 2026-12-01, prototype v4)
  - `slot`: the slot (or fold) itself, which a drag that ends on the edge
    it started from picks

-}
type alias StripPoint =
    { nearest : Maybe Period
    , edge : Posix
    , slot : Period
    }


{-| A press on the strip: where it started, the bars of the strip (a range
without any bar is not applied), and the range dragged so far, shown but not
applied until release; `Nothing` while the press has not moved.

`endGrab`: the press was on an end line of the picked range, so `anchor` is
the other end and the drag moves only the grabbed one; a grab that never
moves changes nothing (no click, no clearing).

-}
type alias StripDrag =
    { anchor : StripPoint
    , bars : List Period
    , range : Maybe Period
    , endGrab : Bool
    , geometry : StripGeometry
    }


{-| Where the strip is on the page and what each part of it points at, taken
at the press: while the button is down the drag follows the pointer anywhere
on the page by its x alone (it used to stop once the pointer left the 32 px
strip or the popover). `left`: the page x of the strip's drawing area;
`zones`: from-x, to-x and the point of each half slot or fold, in order.
-}
type alias StripGeometry =
    { left : Float
    , zones : List ( Float, Float, StripPoint )
    }


{-| The point at page x `x`: the zone under it, or before the first or after
the last zone the strip's first or last edge. `Nothing` without zones.
-}
stripPointAt : StripGeometry -> Float -> Maybe StripPoint
stripPointAt geometry x =
    let
        local =
            x - geometry.left

        go zones =
            case zones of
                [ ( _, _, point ) ] ->
                    Just point

                ( _, until, point ) :: rest ->
                    if local < until then
                        Just point

                    else
                        go rest

                [] ->
                    Nothing
    in
    go geometry.zones


{-| With a dragged period (or one typed as a range), a click on the strip
clears it; with none or one day, a click picks a bar (as in Adva's
prototype).
-}
stripClickClears : Model -> Bool
stripClickClears model =
    model.timeMode == DateRange && model.period /= Nothing


{-| How the period is picked; the period itself is what filters.
-}
type TimeMode
    = AnyTime
    | OneDay
    | DateRange


type alias Config =
    { fiatCode : String
    , tracingMode : TracingMode
    }


type alias Result =
    { hiddenTxs : Set Id
    , hiddenAggEdges : Set ( Id, Id )
    , hiddenConversions : Set ( Id, Id )
    , hiddenAddresses : Set Id
    , greyedAddresses : Set Id
    }


init : Model
init =
    { hideTiny = False
    , limit = 10
    , timeMode = AnyTime
    , period = Nothing
    , excludedAssets = Set.empty
    , showHiddenGrey = False
    , editingLimit = False
    , stripDrag = Nothing
    , stripHover = Nothing
    , stripHoverSlot = Nothing
    , lastAssetNudge = 0
    }


emptyResult : Result
emptyResult =
    { hiddenTxs = Set.empty
    , hiddenAggEdges = Set.empty
    , hiddenConversions = Set.empty
    , hiddenAddresses = Set.empty
    , greyedAddresses = Set.empty
    }


{-| Number of active filters, for the toolbar badge and the chips.
-}
activeCount : Model -> Int
activeCount m =
    [ m.hideTiny
    , m.period /= Nothing
    , not (Set.isEmpty m.excludedAssets)
    ]
        |> List.filter identity
        |> List.length


isActive : Model -> Bool
isActive =
    activeCount >> (<) 0


apply : Config -> Model -> Network -> Result
apply config model network =
    if not (isActive model) then
        emptyResult

    else
        case config.tracingMode of
            TransactionTracingMode ->
                applyTx config model network

            AggregateTracingMode ->
                applyAgg config model network


applyTx : Config -> Model -> Network -> Result
applyTx config model network =
    let
        partners =
            swapPartnerAssets network

        hiddenTxs =
            network.txs
                |> Dict.filter (\_ tx -> not (txPasses config model partners tx))
                |> Dict.keys
                |> Set.fromList

        ( touched, active ) =
            network.txs
                |> Dict.foldl
                    (\id tx ( t, a ) ->
                        let
                            ids =
                                Tx.listAddressesForTx tx
                                    |> List.map (Tuple.second >> .id)
                                    |> Set.fromList
                        in
                        ( Set.union ids t
                        , if Set.member id hiddenTxs then
                            a

                          else
                            Set.union ids a
                        )
                    )
                    ( Set.empty, Set.empty )

        ( hiddenAddresses, greyedAddresses ) =
            splitProtected network (Set.diff touched active)
    in
    { emptyResult
        | hiddenTxs = hiddenTxs
        , hiddenConversions =
            network.conversions
                |> Dict.filter
                    (\( input, output ) _ ->
                        Set.member input hiddenTxs || Set.member output hiddenTxs
                    )
                |> Dict.keys
                |> Set.fromList
        , hiddenAddresses = hiddenAddresses
        , greyedAddresses = greyedAddresses
    }


applyAgg : Config -> Model -> Network -> Result
applyAgg config model network =
    let
        hiddenAggEdges =
            network.aggEdges
                |> Dict.filter (\_ edge -> not (aggEdgePasses config model edge))
                |> Dict.keys
                |> Set.fromList

        ( touched, active ) =
            network.aggEdges
                |> Dict.foldl
                    (\key edge ( t, a ) ->
                        let
                            ids =
                                Set.fromList [ edge.a, edge.b ]
                        in
                        ( Set.union ids t
                        , if Set.member key hiddenAggEdges then
                            a

                          else
                            Set.union ids a
                        )
                    )
                    ( Set.empty, Set.empty )

        ( hiddenAddresses, greyedAddresses ) =
            splitProtected network (Set.diff touched active)
    in
    { emptyResult
        | hiddenAggEdges = hiddenAggEdges
        , hiddenAddresses = hiddenAddresses
        , greyedAddresses = greyedAddresses
    }


splitProtected : Network -> Set Id -> ( Set Id, Set Id )
splitProtected network =
    Set.partition
        (\id ->
            Dict.get id network.addresses
                |> Maybe.map (.isStartingPoint >> not)
                |> Maybe.withDefault True
        )


{-| What `apply` depends on, without what changes on every pan, drag or
hover (positions, hover and selection flags). Equal inputs give an equal
result, so a caller can skip `apply`, which costs milliseconds on a large
graph, while the user only moves things around.
-}
type alias Inputs =
    { config : Config
    , model : Model
    , txs : List Id

    -- with whether it is a starting point
    , addresses : List ( Id, Bool )

    -- with whether both directions have loaded
    , aggEdges : List ( ( Id, Id ), Bool )
    , conversions : List ( Id, Id )
    }


inputs : Config -> Model -> Network -> Inputs
inputs config model network =
    { config = config
    , model = model
    , txs = Dict.keys network.txs
    , addresses = Dict.foldr (\id a acc -> ( id, a.isStartingPoint ) :: acc) [] network.addresses
    , aggEdges =
        Dict.foldr
            (\key e acc -> ( key, RemoteData.isSuccess e.a2b && RemoteData.isSuccess e.b2a ) :: acc)
            []
            network.aggEdges
    , conversions = Dict.keys network.conversions
    }



-- TRANSACTIONS


txPasses : Config -> Model -> Dict Id String -> Tx -> Bool
txPasses config model partners tx =
    assetPasses model partners tx
        && valuePasses model (txFiatValue config.fiatCode tx)
        && timePasses model (Tx.getRawTimestamp tx)


assetPasses : Model -> Dict Id String -> Tx -> Bool
assetPasses model partners tx =
    let
        included asset =
            not (Set.member asset model.excludedAssets)
    in
    included (txAsset tx)
        || (Dict.get tx.id partners
                |> Maybe.map included
                |> Maybe.withDefault False
           )


valuePasses : Model -> Maybe Float -> Bool
valuePasses model value =
    case ( model.hideTiny, value ) of
        ( True, Just v ) ->
            v >= model.limit

        _ ->
            True


timePasses : Model -> Int -> Bool
timePasses model seconds =
    case model.period of
        Nothing ->
            True

        Just { from, until } ->
            let
                ms =
                    seconds * 1000
            in
            ms >= Time.posixToMillis from && ms <= Time.posixToMillis until


{-| The fiat value the value filter compares, see the module docs.
-}
txFiatValue : String -> Tx -> Maybe Float
txFiatValue fiatCode tx =
    case tx.type_ of
        Account t ->
            Locale.getFiatValue fiatCode t.value

        Utxo t ->
            -- design review 2026-11-27: the outputs shown on the graph; a tx with none
            -- shown (only its inputs are on the graph) by its shown inputs
            let
                shownValues =
                    Dict.values
                        >> List.filter (.address >> (/=) Nothing)
                        >> List.filterMap (.values >> Locale.getFiatValue fiatCode)
            in
            case ( shownValues t.outputs, shownValues t.inputs ) of
                ( (_ :: _) as shownOutputs, _ ) ->
                    List.maximum shownOutputs

                ( [], (_ :: _) as shownInputs ) ->
                    Just (List.sum shownInputs)

                ( [], [] ) ->
                    Locale.getFiatValue fiatCode t.raw.totalOutput


txAsset : Tx -> String
txAsset =
    Tx.getRawTx >> Tx.getAssetFromRawTx >> String.toLower


{-| For each swap leg on the graph, the asset of the other leg.
-}
swapPartnerAssets : Network -> Dict Id String
swapPartnerAssets network =
    network.conversions
        |> Dict.foldl
            (\( input, output ) conversion acc ->
                acc
                    |> Dict.insert input (legAsset network output conversion.raw.toAssetSymbol)
                    |> Dict.insert output (legAsset network input conversion.raw.fromAssetSymbol)
            )
            Dict.empty


legAsset : Network -> Id -> Maybe String -> String
legAsset network id symbol =
    case Dict.get id network.txs of
        Just tx ->
            txAsset tx

        Nothing ->
            symbol
                |> Maybe.withDefault (Id.network id)
                |> String.toLower



-- AGGREGATED EDGES


aggEdgePasses : Config -> Model -> AggEdge -> Bool
aggEdgePasses config model edge =
    let
        values =
            aggEdgeValues edge

        included =
            values
                |> List.filter (\( asset, _ ) -> not (Set.member asset model.excludedAssets))

        assetOk =
            List.isEmpty values
                || List.any (\( _, v ) -> v.value /= 0) included

        fiat =
            included
                |> List.map (Tuple.second >> Locale.getFiatValue config.fiatCode)
                |> List.foldl (Maybe.map2 (+)) (Just 0)
    in
    assetOk
        && (List.isEmpty values || valuePasses model fiat)


{-| Per asset, both directions together.
-}
aggEdgeValues : AggEdge -> List ( String, Api.Data.Values )
aggEdgeValues edge =
    let
        native =
            Id.network edge.a |> String.toLower

        ofDirection =
            RemoteData.toMaybe
                >> Maybe.andThen identity
                >> Maybe.map
                    (\n ->
                        ( native, n.value )
                            :: (n.tokenValues
                                    |> Maybe.withDefault Dict.empty
                                    |> Dict.toList
                                    |> List.map (Tuple.mapFirst String.toLower)
                               )
                    )
                >> Maybe.withDefault []
    in
    (ofDirection edge.a2b ++ ofDirection edge.b2a)
        |> List.foldl
            (\( asset, v ) acc ->
                Dict.update asset
                    (Maybe.map (addValues v) >> Maybe.withDefault v >> Just)
                    acc
            )
            Dict.empty
        |> Dict.toList


addValues : Api.Data.Values -> Api.Data.Values -> Api.Data.Values
addValues a b =
    { value = a.value + b.value
    , fiatValues =
        a.fiatValues
            |> List.map
                (\r ->
                    { r
                        | value =
                            r.value
                                + (b.fiatValues
                                    |> List.filter (.code >> (==) r.code)
                                    |> List.map .value
                                    |> List.sum
                                  )
                    }
                )
    }



-- ASSETS


{-| The assets on the graph, for the asset choice in the popover.
-}
assetsOnGraph : TracingMode -> Network -> List String
assetsOnGraph mode network =
    (case mode of
        TransactionTracingMode ->
            Dict.values network.txs |> List.map txAsset

        AggregateTracingMode ->
            Dict.values network.aggEdges |> List.concatMap (aggEdgeValues >> List.map Tuple.first)
    )
        |> Set.fromList
        |> Set.toList


{-| How many transfers (or aggregated edges) on the graph are worth less than
`limit`, whether or not "hide tiny transfers" is on: the popover says how much
the switch hides before it is flipped. Unpriced ones never count.
-}
countBelowLimit : String -> TracingMode -> Float -> Network -> Int
countBelowLimit fiatCode mode limit network =
    let
        below =
            Maybe.map (\v -> v < limit) >> Maybe.withDefault False
    in
    case mode of
        TransactionTracingMode ->
            network.txs
                |> Dict.values
                |> List.filter (txFiatValue fiatCode >> below)
                |> List.length

        AggregateTracingMode ->
            network.aggEdges
                |> Dict.values
                |> List.filter
                    (\edge ->
                        case aggEdgeValues edge of
                            [] ->
                                False

                            values ->
                                values
                                    |> List.map (Tuple.second >> Locale.getFiatValue fiatCode)
                                    |> List.foldl (Maybe.map2 (+)) (Just 0)
                                    |> below
                    )
                |> List.length



-- TIME


{-| The whole day `t` falls on, in `zone`.
-}
dayBounds : Time.Zone -> Posix -> Period
dayBounds zone t =
    let
        from =
            Time.Extra.floor Time.Extra.Day zone t
    in
    { from = from
    , until = Time.Extra.add Time.Extra.Day 1 zone from |> Time.posixToMillis |> (+) -1 |> Time.millisToPosix
    }


{-| The start of the day a date field holds ("2026-03-02"), in `zone`.
-}
fromDateString : Time.Zone -> String -> Maybe Posix
fromDateString zone str =
    Date.fromIsoString str
        |> Result.toMaybe
        |> Maybe.map
            (\d ->
                Time.Extra.partsToPosix zone
                    { year = Date.year d
                    , month = Date.month d
                    , day = Date.day d
                    , hour = 0
                    , minute = 0
                    , second = 0
                    , millisecond = 0
                    }
            )


{-| The value for a date field.
-}
toDateString : Time.Zone -> Posix -> String
toDateString zone =
    Date.fromPosix zone >> Date.toIsoString


{-| One bar of the activity strip: the number of transfers in `period`.
`gapBefore` is the number of days without transfers the strip leaves out
right before this bar, see `activity`.
-}
type alias Bucket =
    { period : Period
    , count : Int
    , gapBefore : Maybe Int
    }


{-| Transfers on the graph per bar, for the activity strip: from the day of
the first transfer to the day of the last. Only transfers that pass the asset
and value filters count, so the strip shows what the time filter picks from.
Empty in the aggregated mode, which has no times.

As in the design prototype (v3):

  - A bar is a day, a week or 30 days: the shortest that leaves at most
    `maxBuckets` bars. Never less than a day, the filter has no hours.
  - Which quiet stretches are folded (design notes of 2026-12-01): a pause
    of at least four weeks that is also at least a quarter of the case's
    span. When none is, but the pauses of four weeks or more together are
    more than half the span, the longest of them are folded instead. At most
    `maxFolds`, the longest. The first bar after a fold carries the fold's
    length in days in `gapBefore`.
  - `unfold` leaves that many of the shortest folds open again: the strip
    asks for it when the bars would otherwise leave space unused.

-}
activity : String -> Time.Zone -> Int -> Int -> TracingMode -> Model -> Network -> List Bucket
activity fiatCode zone maxBuckets unfold mode model network =
    let
        partners =
            swapPartnerAssets network

        counted =
            network.txs
                |> Dict.values
                |> List.filter
                    (\tx ->
                        assetPasses model partners tx
                            && valuePasses model (txFiatValue fiatCode tx)
                    )
                |> List.map (\tx -> Tx.getRawTimestamp tx * 1000 |> Time.millisToPosix)
    in
    case ( mode, counted |> List.map Time.posixToMillis |> List.minimum ) of
        ( TransactionTracingMode, Just first ) ->
            let
                start =
                    Time.Extra.floor Time.Extra.Day zone (Time.millisToPosix first)

                perDay =
                    counted
                        |> List.foldl
                            (\t -> Dict.update (Time.Extra.diff Time.Extra.Day zone start t) (Maybe.withDefault 0 >> (+) 1 >> Just))
                            Dict.empty

                days =
                    (Dict.keys perDay |> List.maximum |> Maybe.withDefault 0) + 1

                layouts =
                    List.map (stripLayout unfold perDay days) [ 1, 7, 30 ]

                layout =
                    layouts
                        |> List.filter (\l -> l.bars <= maxBuckets)
                        |> List.head
                        |> Maybe.Extra.orElse (List.reverse layouts |> List.head)

                dayStart d =
                    Time.Extra.add Time.Extra.Day d zone start
            in
            case layout of
                Just { daysPerBar, bins, folds } ->
                    let
                        binCount =
                            ceiling (toFloat days / toFloat daysPerBar)

                        folded i =
                            List.any (\( a, b ) -> i > a && i < b) folds

                        gapBefore i =
                            folds
                                |> List.filter (\( _, b ) -> b == i)
                                |> List.head
                                |> Maybe.map (\( a, b ) -> (b - a - 1) * daysPerBar)
                    in
                    List.range 0 (binCount - 1)
                        |> List.filter (folded >> not)
                        |> List.map
                            (\i ->
                                let
                                    from =
                                        i * daysPerBar

                                    until =
                                        min (days - 1) (from + daysPerBar - 1)
                                in
                                { period =
                                    { from = dayStart from
                                    , until = dayStart (until + 1) |> Time.posixToMillis |> (+) -1 |> Time.millisToPosix
                                    }
                                , count = Dict.get i bins |> Maybe.withDefault 0
                                , gapBefore = gapBefore i
                                }
                            )

                Nothing ->
                    []

        _ ->
            []


{-| At most this many quiet stretches are folded, the longest.
-}
maxFolds : Int
maxFolds =
    3


{-| The strip with bars of `daysPerBar` days: the transfers per bar (`bins`, by
bar number), the folded stretches (bar before, bar after; both have
transfers) and how many bars are left to draw.
-}
stripLayout : Int -> Dict Int Int -> Int -> Int -> { daysPerBar : Int, bins : Dict Int Int, folds : List ( Int, Int ), bars : Int }
stripLayout unfold perDay days daysPerBar =
    let
        bins =
            Dict.foldl (\d v -> Dict.update (d // daysPerBar) (Maybe.withDefault 0 >> (+) v >> Just)) Dict.empty perDay

        active =
            Dict.keys bins

        -- four weeks, in bars; a fold of a single bar would win nothing
        minEmpty =
            max 2 (ceiling (28 / toFloat daysPerBar))

        quietDays ( a, b ) =
            (b - a - 1) * daysPerBar

        -- longest first
        pauses =
            List.map2 Tuple.pair active (List.drop 1 active)
                |> List.filter (\( a, b ) -> b - a - 1 >= minEmpty)
                |> List.sortBy (\( a, b ) -> a - b)

        long =
            List.filter (\pause -> quietDays pause * 4 >= days) pauses

        folds =
            (if not (List.isEmpty long) then
                long

             else if List.sum (List.map quietDays pauses) * 2 > days then
                pauses

             else
                []
            )
                |> List.take maxFolds
                |> (\chosen -> List.take (List.length chosen - unfold) chosen)
                |> List.sortBy Tuple.first

        binCount =
            ceiling (toFloat days / toFloat daysPerBar)
    in
    { daysPerBar = daysPerBar
    , bins = bins
    , folds = folds
    , bars = binCount - List.sum (List.map (\( a, b ) -> b - a - 1) folds)
    }
