module Scenario.CenterLoadedGraphTest exposing (suite)

{-| A graph that arrives through the `deserialized` port -- handed over to a
new tab ("Open in new tab", Ctrl/Cmd+D), opened from a `.gs` file or an
`?import=` link -- keeps the coordinates it was saved with. The `.gs` format
stores no viewport, so the new graph used to show at the initial transform:
often off-screen or off-center. Once loaded, the view is fitted to the graph
exactly as the toolbar's fit button does it.

The txs of a file only join the graph when the bulk tx request answers, so the
view must be fitted again then: a handed-over selection of txs alone is an
empty graph until that response.

-}

import Api.Data
import Dict
import Effect.Api
import Effect.Pathfinder
import Expect exposing (Expectation)
import Fixtures.Api as Fixture
import Json.Decode
import Json.Encode
import Model exposing (Effect(..), Msg(..))
import Model.Graph.Transform as Transform
import Msg.Pathfinder
import Number.Bounded as Bounded
import Support.MainApp as App exposing (App)
import Test exposing (Test, describe, test)


txHash : String
txHash =
    "04d92601677d62a985310b61a301e74870fa942c8be0648e16b1db23b996a8cd"


{-| A `.gs` graph as `Encode.Pathfinder` writes it, far away from the origin
the initial transform looks at. The tx sits below both addresses, so a fit
that ignores it is centered too high.
-}
gs : { addresses : Bool, tx : Bool } -> ( String, Json.Encode.Value )
gs with =
    let
        id value =
            Json.Encode.list Json.Encode.string [ "btc", value ]

        address value x =
            Json.Encode.list identity
                [ id value
                , Json.Encode.float x
                , Json.Encode.float 300
                , Json.Encode.bool False
                ]
    in
    ( "far-away.gs"
    , Json.Encode.list identity
        [ Json.Encode.string "pathfinder"
        , Json.Encode.string "1"
        , Json.Encode.string "far away"
        , Json.Encode.list identity
            (if with.addresses then
                [ address "1Archive1n2C579dMsAu3iC6tWzuQJz8dN" 500
                , address "addressB" 520
                ]

             else
                []
            )
        , Json.Encode.list identity
            (if with.tx then
                [ Json.Encode.list identity
                    [ id txHash
                    , Json.Encode.float 510
                    , Json.Encode.float 340
                    , Json.Encode.bool False
                    , Json.Encode.int 0
                    ]
                ]

             else
                []
            )
        , Json.Encode.list identity []
        , Json.Encode.list identity []
        ]
    )


ready : App
ready =
    App.initAt "/pathfinder"
        |> App.step (BrowserGotCapabilities { networks = [] })
        |> App.step (BrowserGotStatistics stats)


stats : Api.Data.Stats
stats =
    Json.Decode.decodeString Api.Data.statsDecoder Fixture.stats
        |> Result.withDefault { currencies = [], version = "", requestTimestamp = "" }


{-| Answers the load's bulk tx request with the tx fixture.
-}
respondTxs : App -> App
respondTxs app =
    let
        response =
            Json.Decode.decodeString Api.Data.txDecoder Fixture.txUtxo
                |> Result.map (\tx -> [ ( txHash, tx ) ])
                |> Result.withDefault []
    in
    App.effects app
        |> List.filterMap
            (\eff ->
                case eff of
                    PathfinderEffect (Effect.Pathfinder.ApiEffect (Effect.Api.BulkGetTxEffect _ toMsg)) ->
                        Just (PathfinderMsg (toMsg response))

                    _ ->
                        Nothing
            )
        |> List.foldl App.step app


{-| Where the view is headed: a fit animates, so this is the transition's end.
-}
target : App -> ( Float, Float, Float )
target app =
    let
        coords =
            case (App.model app).pathfinder.transform.state of
                Transform.Transitioning { to } ->
                    to

                Transform.Settled c ->
                    c
    in
    ( coords.x, coords.y, Bounded.value coords.z )


expectFitted : App -> Expectation
expectFitted app =
    target app
        |> Expect.equal (target (App.step (PathfinderMsg Msg.Pathfinder.UserClickedFitGraph) app))


txsOnGraph : App -> Int
txsOnGraph app =
    Dict.size (App.model app).pathfinder.network.txs


suite : Test
suite =
    describe "a graph loaded through the deserialized port"
        [ test "without txs is fitted as soon as it is loaded" <|
            \_ ->
                ready
                    |> App.step (BrowserGotDeserializedGS (gs { addresses = True, tx = False }))
                    |> expectFitted
        , test "with txs is fitted again once they have arrived" <|
            \_ ->
                ready
                    |> App.step (BrowserGotDeserializedGS (gs { addresses = True, tx = True }))
                    |> respondTxs
                    |> Expect.all
                        [ expectFitted
                        , txsOnGraph >> Expect.equal 1
                        ]
        , test "of txs alone is fitted once they have arrived" <|
            \_ ->
                ready
                    |> App.step (BrowserGotDeserializedGS (gs { addresses = False, tx = True }))
                    |> respondTxs
                    |> Expect.all
                        [ expectFitted
                        , txsOnGraph >> Expect.equal 1
                        ]
        ]
