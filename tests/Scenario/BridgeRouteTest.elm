module Scenario.BridgeRouteTest exposing (suite)

{-| A bridge row names the same-tx transfers that carry the bridged asset from
its origin to the source leg (`from_route`) and from the destination leg onward
(`to_route`). Once the legs are paired, those transfers are loaded as ordinary
txs, the source route left of the source leg with its first transfer furthest
left, the destination route right of the destination leg, so the contracts in
between stay visible. A route tx shares its hash with a leg whose conversions
drew it, so it must not ask for that hash's conversions again.

Shaped after pol 0x9de7…f335: the user's EOA pays a Rango router (T360), the
router pays the burner (T367), the burner burns (T370, the source leg); on eth
the minter pays the EOA (T12, the destination leg), which pays on (T15).

-}

import Animation
import Api.Data
import Dict
import Effect.Api
import Expect
import Fixtures.Api as Fixture
import Http
import Json.Decode
import List.Extra
import Model
import Model.Pathfinder.Id exposing (Id)
import Model.Pathfinder.Network exposing (FindPosition(..))
import Model.Pathfinder.Tx as Tx
import Msg.Pathfinder exposing (Msg(..))
import Set
import Support.App as App exposing (App)
import Support.MainApp as MainApp
import Support.SwapFixture exposing (txRequest)
import Test exposing (Test, describe, test)
import Update.Pathfinder.Network
import Util exposing (removeLeading0x)


polHash : String
polHash =
    "9de7ca2ded8a7c7425d17b7f0c419afe5aa2fd531fbded2a684ae99e2555f335"


ethHash : String
ethHash =
    String.repeat 32 "6c"


eoa : String
eoa =
    "0x" ++ String.repeat 40 "e"


rango : String
rango =
    "0x" ++ String.repeat 40 "6"


burner : String
burner =
    "0x" ++ String.repeat 40 "5"


minter : String
minter =
    "0x" ++ String.repeat 40 "c"


onward : String
onward =
    "0x" ++ String.repeat 40 "a"


zero : String
zero =
    "0x" ++ String.repeat 40 "0"


{-| A USDC transfer: `currency` is the token's ticker, `network` the network,
as the API answers a token transfer.
-}
accountTx : String -> String -> String -> String -> String -> Api.Data.Tx
accountTx network hash identifier from to =
    Api.Data.TxTxAccount
        { contractCreation = Nothing
        , currency = "usdc"
        , fee = Nothing
        , fromAddress = from
        , height = 1
        , identifier = identifier
        , isExternal = Nothing
        , network = network
        , timestamp = 1788254088
        , toAddress = to
        , tokenTxId = Nothing
        , txHash = hash
        , txType = "account"
        , value = { fiatValues = [], value = 1 }
        }


sourceLeg : Api.Data.Tx
sourceLeg =
    accountTx "pol" polHash (polHash ++ "_T370") burner zero


destinationLeg : Api.Data.Tx
destinationLeg =
    accountTx "eth" ethHash (ethHash ++ "_T12") minter eoa


{-| The route transfers, in flow order.
-}
routeTxs : List Api.Data.Tx
routeTxs =
    [ accountTx "pol" polHash (polHash ++ "_T360") eoa rango
    , accountTx "pol" polHash (polHash ++ "_T367") rango burner
    , accountTx "eth" ethHash (ethHash ++ "_T15") eoa onward
    ]


bridge : Api.Data.ExternalConversion
bridge =
    { conversionType = Api.Data.ExternalConversionConversionTypeBridgeTx
    , fromAddress = burner
    , fromAmount = "1"
    , fromAsset = "native"
    , fromAssetTransfer = polHash ++ "_T370"
    , fromIsSupportedAsset = True
    , fromNetwork = "pol"
    , toAddress = eoa
    , toAmount = "1"
    , toAsset = "native"
    , toAssetTransfer = ethHash ++ "_T12"
    , toIsSupportedAsset = True
    , toNetwork = "eth"
    , fromAssetSymbol = Nothing
    , toAssetSymbol = Nothing
    , fromAssetDecimals = Nothing
    , toAssetDecimals = Nothing
    , fromAmountFiatValues = Nothing
    , toAmountFiatValues = Nothing
    , protocol = Just "cctp"
    , protocolApp = Nothing
    , transferId = Nothing
    , fromRoute = Just [ polHash ++ "_T360", polHash ++ "_T367" ]
    , toRoute = Just [ ethHash ++ "_T15" ]
    }


{-| The source leg opened, its conversions answered with `conversion`, and the
destination leg it asks for answered.
-}
paired : Api.Data.ExternalConversion -> App
paired conversion =
    App.init
        |> App.step (BrowserGotTx (txRequest (polHash ++ "_T370")) sourceLeg)
        |> App.respond
            (\eff ->
                case eff of
                    Effect.Api.GetConversionEffect _ toMsg ->
                        Just (toMsg [ conversion ])

                    _ ->
                        Nothing
            )
        |> answerLeg destinationLeg


{-| A leg or route tx request: both are fetched as conversion legs, so a 404
ends quietly. The id is `network:hash_T<n>`.
-}
legRequest : Effect.Api.Effect Msg -> Maybe ( String, Api.Data.Tx -> Msg )
legRequest eff =
    case eff of
        Effect.Api.GetConversionLegEffect { currency, txHash } toMsg ->
            Just ( currency ++ ":" ++ removeLeading0x txHash, toMsg )

        _ ->
            Nothing


txKey : Api.Data.Tx -> String
txKey tx =
    let
        ( network, id ) =
            Tx.getTxId tx
    in
    network ++ ":" ++ id


{-| Answers the request for `tx` with it, if one is pending.
-}
answerWith : List Api.Data.Tx -> Effect.Api.Effect Msg -> Maybe Msg
answerWith txs =
    legRequest
        >> Maybe.andThen
            (\( key, toMsg ) ->
                txs
                    |> List.Extra.find (txKey >> (==) key)
                    |> Maybe.map toMsg
            )


{-| The route txs requested: the leg requests that name no leg.
-}
requestedTxs : App -> List String
requestedTxs =
    App.apiEffects
        >> List.filterMap (legRequest >> Maybe.map Tuple.first)
        >> List.filter (\key -> not (List.member key (List.map txKey [ sourceLeg, destinationLeg ])))


{-| Answers the route tx requests one at a time; with the conversions requests
each answer produced.
-}
answerRoute : App -> ( App, List String )
answerRoute app =
    let
        answers =
            App.apiEffects app
                |> List.filterMap
                    (answerWith routeTxs)
    in
    answers
        |> List.foldl
            (\msg ( acc, conversions ) ->
                let
                    next =
                        App.step msg acc
                in
                ( next
                , conversions
                    ++ List.filterMap
                        (\eff ->
                            case eff of
                                Effect.Api.GetConversionEffect { txHash } _ ->
                                    Just txHash

                                _ ->
                                    Nothing
                        )
                        (App.apiEffects next)
                )
            )
            ( app, [] )


{-| Answers every address request of the last step with the fixture address,
and the conversions request with `conversions`.
-}
answerAddressesAnd : List Api.Data.ExternalConversion -> App -> App
answerAddressesAnd conversions =
    App.respond
        (\eff ->
            case eff of
                Effect.Api.GetAddressEffect req toMsg ->
                    Json.Decode.decodeString Api.Data.addressDecoder Fixture.address
                        |> Result.toMaybe
                        |> Maybe.map (\a -> toMsg { a | currency = req.currency, address = req.address })

                Effect.Api.GetConversionEffect _ toMsg ->
                    Just (toMsg conversions)

                _ ->
                    Nothing
        )


answerLeg : Api.Data.Tx -> App -> App
answerLeg leg =
    App.respond (answerWith [ leg ])


baseTx : Api.Data.Tx
baseTx =
    accountTx "pol" polHash polHash eoa rango


{-| As a deep link opens a tx: with its addresses.
-}
baseRequest : Msg.Pathfinder.AddingTxConfig
baseRequest =
    let
        request =
            txRequest polHash
    in
    { request | loadAddresses = True }


{-| As the live tx opens: its base tx (the EOA paying Rango native POL) first,
with its addresses, then the bridge found through its conversions, then the
route.
-}
openedFromBaseTx : App
openedFromBaseTx =
    App.init
        |> App.step (BrowserGotTx baseRequest baseTx)
        |> answerAddressesAnd [ bridge ]
        |> answerLeg sourceLeg
        |> answerLeg destinationLeg
        |> answerAddressesThenRoute


{-| The legs' addresses arrive before the route, as they do live.
-}
answerAddressesThenRoute : App -> App
answerAddressesThenRoute =
    App.respond
        (\eff ->
            case eff of
                Effect.Api.GetAddressEffect req toMsg ->
                    Json.Decode.decodeString Api.Data.addressDecoder Fixture.address
                        |> Result.toMaybe
                        |> Maybe.map (\a -> toMsg { a | currency = req.currency, address = req.address })

                _ ->
                    answerWith routeTxs eff
        )


{-| The source leg opened and its conversions answered with `conversions`.
-}
noted : List Api.Data.ExternalConversion -> App
noted conversions =
    let
        opened =
            App.init
                |> App.step (BrowserGotTx (txRequest (polHash ++ "_T370")) sourceLeg)
    in
    case Dict.get ( "pol", polHash ++ "_T370" ) (App.model opened).network.txs of
        Just leg ->
            App.step (BrowserGotConversions Set.empty leg conversions) opened

        Nothing ->
            opened


{-| A CCTP burn whose mint is still pending (arb 0x009afd15…65c8b5): only the
source side and its route are known.
-}
halfRow : Api.Data.ExternalConversion
halfRow =
    { bridge
        | toAssetTransfer = "pending"
        , toIsSupportedAsset = False
        , toRoute = Nothing
    }


{-| Both legs known, the destination's token outside the registry, on a network
the graph does not serve: no edge, a note.
-}
oneSidedRow : Api.Data.ExternalConversion
oneSidedRow =
    { bridge
        | toNetwork = "hyperevm"
        , toIsSupportedAsset = False
        , toRoute = Nothing
    }


notes : App -> List Tx.UnsupportedConversion
notes app =
    (App.model app).network.txs
        |> Dict.values
        |> List.concatMap .unsupportedConversions


addressCoords : Id -> App -> Maybe { x : Float, y : Float }
addressCoords id app =
    Dict.get id (App.model app).network.addresses
        |> Maybe.map (\a -> { x = a.x, y = Animation.getTo a.y })


coords : Id -> App -> Maybe { x : Float, y : Float }
coords id app =
    Dict.get id (App.model app).network.txs
        |> Maybe.map Tx.toFinalCoords


suite : Test
suite =
    describe "a bridge's route transfers"
        [ test "are requested once the legs are paired" <|
            \_ ->
                paired bridge
                    |> requestedTxs
                    |> List.sort
                    |> Expect.equal
                        [ "eth:" ++ ethHash ++ "_T15"
                        , "pol:" ++ polHash ++ "_T360"
                        , "pol:" ++ polHash ++ "_T367"
                        ]
        , test "ask for no conversions of their own" <|
            \_ ->
                paired bridge
                    |> answerRoute
                    |> Tuple.second
                    |> Expect.equal []
        , test "go on the legs' row, the source route left in flow order, the destination route right" <|
            \_ ->
                let
                    app =
                        paired bridge |> answerRoute |> Tuple.first

                    at network identifier =
                        coords ( network, identifier ) app
                in
                Maybe.map5
                    (\src dst t360 t367 t15 ->
                        [ ( t360.x - src.x, t360.y - src.y )
                        , ( t367.x - src.x, t367.y - src.y )
                        , ( t15.x - dst.x, t15.y - dst.y )
                        ]
                    )
                    (at "pol" (polHash ++ "_T370"))
                    (at "eth" (ethHash ++ "_T12"))
                    (at "pol" (polHash ++ "_T360"))
                    (at "pol" (polHash ++ "_T367"))
                    (at "eth" (ethHash ++ "_T15"))
                    |> Expect.equal (Just [ ( -16, 0 ), ( -8, 0 ), ( 8, 0 ) ])
        , test "a route already on the graph is not requested again" <|
            \_ ->
                let
                    app =
                        paired bridge |> answerRoute |> Tuple.first
                in
                case Dict.get ( "pol", polHash ++ "_T370" ) (App.model app).network.txs of
                    Just leg ->
                        app
                            |> App.step (BrowserGotConversions Set.empty leg [ bridge ])
                            |> requestedTxs
                            |> Expect.equal []

                    Nothing ->
                        Expect.fail "the source leg is not on the graph"
        , test "drawn from its row, the route goes beside the payer and the payee" <|
            \_ ->
                let
                    -- a token outside the registry: no leg tx is paired, the
                    -- edge runs from the payer to the payee
                    row =
                        { bridge | fromIsSupportedAsset = False }

                    app =
                        App.init
                            |> App.step (BrowserGotTx (txRequest (polHash ++ "_T370")) sourceLeg)
                            |> (\opened ->
                                    case Dict.get ( "pol", polHash ++ "_T370" ) (App.model opened).network.txs of
                                        Just leg ->
                                            App.step (BrowserGotConversions Set.empty leg [ row ]) opened

                                        Nothing ->
                                            opened
                               )
                            |> answerRoute
                            |> Tuple.first

                    model =
                        App.model app

                    -- the payer is the opened leg's sender, beside it
                    legAt =
                        Dict.get ( "pol", polHash ++ "_T370" ) model.network.txs
                            |> Maybe.map Tx.toFinalCoords

                    at network identifier =
                        coords ( network, identifier ) app
                in
                Maybe.map3
                    (\leg t360 t367 ->
                        [ ( t360.x - leg.x, t360.y - leg.y )
                        , ( t367.x - leg.x, t367.y - leg.y )
                        ]
                    )
                    legAt
                    (at "pol" (polHash ++ "_T360"))
                    (at "pol" (polHash ++ "_T367"))
                    |> Expect.all
                        [ Expect.equal (Just [ ( -16, 0 ), ( -8, 0 ) ])
                        , \_ -> at "eth" (ethHash ++ "_T15") |> Expect.notEqual Nothing |> Expect.onFail "the destination route is loaded"
                        ]
        , test "a route still on its way is asked for again, and its second answer changes nothing" <|
            \_ ->
                let
                    app =
                        paired bridge
                in
                case Dict.get ( "pol", polHash ++ "_T370" ) (App.model app).network.txs of
                    Just leg ->
                        let
                            again =
                                App.step (BrowserGotConversions Set.empty leg [ bridge ]) app

                            once =
                                answerRoute app |> Tuple.first

                            twice =
                                App.apiEffects again
                                    |> List.filterMap (answerWith routeTxs)
                                    |> List.foldl App.step once
                        in
                        Expect.all
                            [ \_ -> requestedTxs again |> List.length |> Expect.equal 3
                            , \_ -> (App.model twice).network |> Expect.equal (App.model once).network
                            ]
                            ()

                    Nothing ->
                        Expect.fail "the source leg is not on the graph"
        , test "a route tx answered after a Restart stays off the new graph" <|
            \_ ->
                let
                    app =
                        paired bridge

                    t360 =
                        "pol:" ++ polHash ++ "_T360"

                    restarted =
                        MainApp.initAt "/"
                            |> MainApp.mapModel (\m -> { m | pathfinder = App.model app })
                            |> MainApp.step (Model.PathfinderMsg UserClickedRestartYes)
                            |> MainApp.model
                            |> .pathfinder
                in
                case
                    ( App.apiEffects app
                        |> List.filterMap legRequest
                        |> List.Extra.find (Tuple.first >> (==) t360)
                    , List.head routeTxs
                    )
                of
                    ( Just ( _, toMsg ), Just tx ) ->
                        app
                            |> App.mapModel (always restarted)
                            |> App.step (toMsg tx)
                            |> App.model
                            |> .network
                            |> .txs
                            |> Dict.isEmpty
                            |> Expect.equal True
                            |> Expect.onFail "the late T360 landed on the new graph"

                    _ ->
                        Expect.fail "no T360 request"
        , test "from an origin already on the graph, the chain reads left to right and leaves the base tx's nodes alone" <|
            \_ ->
                let
                    app =
                        openedFromBaseTx

                    before =
                        App.init
                            |> App.step (BrowserGotTx baseRequest baseTx)
                            |> answerAddressesAnd []

                    -- as openedFromBaseTx, before the route arrives
                    legsPaired =
                        App.init
                            |> App.step (BrowserGotTx baseRequest baseTx)
                            |> answerAddressesAnd [ bridge ]
                            |> answerLeg sourceLeg
                            |> answerLeg destinationLeg

                    tx network identifier =
                        coords ( network, identifier ) app

                    address network a =
                        addressCoords ( network, a )

                    chain =
                        [ tx "pol" (polHash ++ "_T360")
                        , tx "pol" (polHash ++ "_T367")
                        , tx "pol" (polHash ++ "_T370")
                        , tx "eth" (ethHash ++ "_T12")
                        , tx "eth" (ethHash ++ "_T15")
                        ]
                in
                case ( address "pol" eoa before, address "pol" rango before ) of
                    ( Just origin, Just router ) ->
                        Expect.all
                            [ \_ ->
                                ( address "pol" eoa app, address "pol" rango app )
                                    |> Expect.equal ( Just origin, Just router )
                                    |> Expect.onFail "the base tx's addresses stay put"
                            , \_ ->
                                -- the first hop's spot between the EOA and
                                -- Rango is the base tx's: it goes below it
                                tx "pol" polHash
                                    |> Expect.equal (coords ( "pol", polHash ) legsPaired)
                                    |> Expect.onFail "the base tx stays put when the route arrives"
                            , \_ ->
                                chain
                                    |> List.map (Maybe.map (\c -> c.x - router.x))
                                    |> Expect.equal
                                        [ -- between the EOA and Rango
                                          Just ((origin.x - router.x) / 2)

                                        -- then one hop after the other
                                        , Just 4
                                        , Just 12
                                        , Just 28
                                        , Just 36
                                        ]
                            , \_ ->
                                Maybe.map2 (\leg payee -> ( payee.x - leg.x, payee.y - leg.y ))
                                    (tx "eth" (ethHash ++ "_T12"))
                                    (address "eth" eoa app)
                                    |> Expect.equal (Just ( 4, 0 ))
                                    |> Expect.onFail "the payee, loaded before the route, sits right of its leg"
                            , \_ ->
                                chain
                                    |> List.filterMap (Maybe.map .y)
                                    |> List.Extra.unique
                                    |> List.length
                                    |> Expect.equal 1
                                    |> Expect.onFail "the chain is on one row"
                            , \_ ->
                                Maybe.map2 (\base hop -> abs (base.y - hop.y) >= 2.5)
                                    (tx "pol" polHash)
                                    (tx "pol" (polHash ++ "_T360"))
                                    |> Expect.equal (Just True)
                                    |> Expect.onFail "the first hop does not overlap the base tx"
                            ]
                            ()

                    _ ->
                        Expect.fail "the base tx's addresses are not on the graph"
        , test "a route tx arriving for a bridge drawn from its row goes between its sender and receiver" <|
            \_ ->
                let
                    -- the EOA and Rango on the graph, from the base tx
                    before =
                        App.init
                            |> App.step (BrowserGotTx baseRequest baseTx)
                            |> answerAddressesAnd []

                    -- no leg tx is paired, so nothing lays the route out again
                    row =
                        { bridge | fromIsSupportedAsset = False }

                    -- far from both addresses: where the route tx goes when
                    -- they are not found
                    slot =
                        { x = 1000, y = 0 }

                    app =
                        case List.head routeTxs of
                            Just t360 ->
                                App.step (BrowserGotRouteTx 0 Set.empty row slot t360) before

                            Nothing ->
                                before
                in
                Maybe.map3 (\origin router hop -> hop.x - (origin.x + router.x) / 2)
                    (addressCoords ( "pol", eoa ) before)
                    (addressCoords ( "pol", rango ) before)
                    (coords ( "pol", polHash ++ "_T360" ) app)
                    |> Expect.equal (Just 0)
        , test "a route tx whose request failed for good is requested again when the bridge is paired again" <|
            \_ ->
                let
                    app =
                        paired bridge

                    t360 =
                        "pol:" ++ polHash ++ "_T360"

                    -- the T360 request fails past its last retry
                    failed =
                        App.apiEffects app
                            |> List.Extra.find
                                (legRequest >> Maybe.map Tuple.first >> (==) (Just t360))
                            |> Maybe.map
                                (\request ->
                                    MainApp.initAt "/"
                                        |> MainApp.mapModel (\m -> { m | pathfinder = App.model app })
                                        |> MainApp.step
                                            (Model.BrowserGotResponseWithHeaders Nothing
                                                (Err ( Http.Timeout, Dict.empty, Effect.Api.map Model.PathfinderMsg request ))
                                            )
                                )
                in
                case ( failed, Dict.get ( "pol", polHash ++ "_T370" ) (App.model app).network.txs ) of
                    ( Just afterFailure, Just leg ) ->
                        app
                            |> App.mapModel (always (MainApp.model afterFailure).pathfinder)
                            |> App.step (BrowserGotConversions Set.empty leg [ bridge ])
                            |> requestedTxs
                            |> List.member t360
                            |> Expect.equal True
                            |> Expect.onFail "the failed T360 is not asked for again"

                    _ ->
                        Expect.fail "no T360 request, or the source leg is not on the graph"
        , test "a route tx beyond one that never arrived is not drawn as paying the bridge" <|
            \_ ->
                let
                    -- T367 (Rango -> burner) fails, T360 (EOA -> Rango)
                    -- arrives: Rango did not pay the burner as far as the
                    -- graph knows, so the two are not one column. The
                    -- burner is put on the graph by hand: this harness keeps
                    -- only the last answer's requests
                    app =
                        App.init
                            |> App.step (BrowserGotTx baseRequest baseTx)
                            |> answerAddressesAnd [ bridge ]
                            |> answerLeg sourceLeg
                            |> answerLeg destinationLeg
                            |> App.mapModel
                                (\m ->
                                    { m
                                        | network =
                                            Update.Pathfinder.Network.addAddressWithPosition m.config (Fixed 30 30) ( "pol", burner ) m.network
                                                |> Tuple.second
                                    }
                                )
                            |> App.respond (answerWith (List.take 1 routeTxs))
                            |> App.step (InternalConversionLoopAddressesLoaded Set.empty bridge)
                in
                Maybe.map2 (\router payer -> router.x /= payer.x)
                    (addressCoords ( "pol", rango ) app)
                    (addressCoords ( "pol", burner ) app)
                    |> Expect.equal (Just True)
                    |> Expect.onFail "Rango and the burner share a column"
        , test "a route tx the API cannot serve (404) opens no dialog" <|
            \_ ->
                let
                    app =
                        paired bridge

                    t360 =
                        "pol:" ++ polHash ++ "_T360"
                in
                case
                    App.apiEffects app
                        |> List.Extra.find (legRequest >> Maybe.map Tuple.first >> (==) (Just t360))
                of
                    Just request ->
                        case
                            MainApp.initAt "/"
                                |> MainApp.mapModel (\m -> { m | pathfinder = App.model app })
                                |> MainApp.step
                                    (Model.BrowserGotResponseWithHeaders Nothing
                                        (Err ( Http.BadStatus 404, Dict.empty, Effect.Api.map Model.PathfinderMsg request ))
                                    )
                                |> MainApp.model
                                |> .dialog
                        of
                            Nothing ->
                                Expect.pass

                            Just _ ->
                                Expect.fail "a 404 on a route tx opened a dialog"

                    Nothing ->
                        Expect.fail "no T360 request"
        , describe "a bridge row drawn as a note"
            [ test "with a pending destination requests its source route" <|
                \_ ->
                    noted [ halfRow ]
                        |> requestedTxs
                        |> List.sort
                        |> Expect.equal
                            [ "pol:" ++ polHash ++ "_T360"
                            , "pol:" ++ polHash ++ "_T367"
                            ]
            , test "with a pending destination puts its source route left of the source leg, in flow order" <|
                \_ ->
                    let
                        app =
                            noted [ halfRow ] |> answerRoute |> Tuple.first

                        at identifier =
                            coords ( "pol", identifier ) app
                    in
                    Maybe.map3
                        (\src t360 t367 ->
                            [ ( t360.x - src.x, t360.y - src.y )
                            , ( t367.x - src.x, t367.y - src.y )
                            ]
                        )
                        (at (polHash ++ "_T370"))
                        (at (polHash ++ "_T360"))
                        (at (polHash ++ "_T367"))
                        |> Expect.equal (Just [ ( -16, 0 ), ( -8, 0 ) ])
            , test "with a pending destination keeps its note and draws no edge" <|
                \_ ->
                    let
                        app =
                            noted [ halfRow ] |> answerRoute |> Tuple.first
                    in
                    ( notes app, Dict.size (App.model app).network.conversions )
                        |> Expect.equal ( notes (noted [ halfRow ]), 0 )
            , test "with an unregistered token on an unserved destination requests its source route" <|
                \_ ->
                    noted [ oneSidedRow ]
                        |> requestedTxs
                        |> List.sort
                        |> Expect.equal
                            [ "pol:" ++ polHash ++ "_T360"
                            , "pol:" ++ polHash ++ "_T367"
                            ]
            , test "the note itself is unchanged" <|
                \_ ->
                    noted [ halfRow ]
                        |> notes
                        |> Expect.equal
                            [ { toAddress = eoa
                              , toNetwork = "eth"
                              , fromChain = Nothing
                              , conversionType = Api.Data.ExternalConversionConversionTypeBridgeTx
                              , protocol = Just "cctp"
                              }
                            ]
            ]
        , test "an opened leg keeps its addresses beside it when the rest of the chain goes down" <|
            \_ ->
                let
                    -- the source leg opened first, with its addresses, then
                    -- the bridge and its route
                    loaded =
                        App.init
                            |> App.step (BrowserGotTx { baseRequest | requestedTxHash = polHash ++ "_T370" } sourceLeg)
                            |> answerAddressesAnd [ bridge ]
                            |> answerLeg destinationLeg
                            |> answerAddressesThenRoute

                    leg =
                        coords ( "pol", polHash ++ "_T370" ) loaded |> Maybe.withDefault { x = 0, y = 0 }

                    -- a node turns up where the route's last hop is, before
                    -- the layout that waits for the route's addresses
                    app =
                        loaded
                            |> App.mapModel
                                (\m ->
                                    { m
                                        | network =
                                            Update.Pathfinder.Network.addAddressWithPosition m.config (Fixed (leg.x - 8) leg.y) ( "pol", "blocker" ) m.network
                                                |> Tuple.second
                                    }
                                )
                            |> App.step (InternalConversionLoopAddressesLoaded Set.empty bridge)
                in
                Expect.all
                    [ \_ ->
                        ( coords ( "pol", polHash ++ "_T367" ) loaded, addressCoords ( "pol", "blocker" ) app )
                            |> Expect.equal ( Just { x = leg.x - 8, y = leg.y }, Just { x = leg.x - 8, y = leg.y } )
                            |> Expect.onFail "the blocker is where the last hop was"
                    , \_ ->
                        ( coords ( "pol", polHash ++ "_T370" ) app, addressCoords ( "pol", burner ) app, addressCoords ( "pol", zero ) app )
                            |> Expect.equal ( Just leg, Just { x = leg.x - 4, y = leg.y }, Just { x = leg.x + 4, y = leg.y } )
                            |> Expect.onFail "the opened leg and its addresses stay on its row"
                    , \_ ->
                        coords ( "pol", polHash ++ "_T367" ) app
                            |> Maybe.map (\c -> ( c.x, c.y > leg.y ))
                            |> Expect.equal (Just ( leg.x - 8, True ))
                            |> Expect.onFail "the route goes down a row"
                    ]
                    ()
        , test "a bridge without a route requests no further txs" <|
            \_ ->
                paired { bridge | fromRoute = Nothing, toRoute = Just [] }
                    |> requestedTxs
                    |> Expect.equal []
        ]
