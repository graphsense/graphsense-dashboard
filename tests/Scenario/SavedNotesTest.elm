module Scenario.SavedNotesTest exposing (suite)

{-| A saved graph carries the annotations of its own nodes and no others: not
those of nodes deleted before the save, nor those of the graph opened before it
in the same tab. Whoever gets the file can read every annotation in it, shown or
not.

The other half is not losing any: the annotation of a tx the API serves under
another id, and the txs (with their annotations) that are not loaded when the
graph is saved.

-}

import Api.Data
import Dict
import Effect.Api
import Effect.Pathfinder exposing (Effect(..))
import Encode.Pathfinder
import Expect
import Fixtures.Api as Fixture
import Json.Decode
import Model.Notification as Notification
import Model.Pathfinder.Deserialize exposing (Deserialized, DeserializedThing)
import Model.Pathfinder.Id exposing (Id)
import Model.Pathfinder.Selection exposing (MultiSelectOptions(..), Selection(..))
import Msg.Pathfinder exposing (Msg(..))
import Msg.Pathfinder.TxDetails as TxDetails
import Support.App as App exposing (App)
import Support.Env as Env
import Test exposing (Test, describe, test)
import Update.Pathfinder


sender : Id
sender =
    ( "eth", "0xsender" )


receiver : Id
receiver =
    ( "eth", "0xreceiver" )


other : Id
other =
    ( "eth", "0xother" )


tx1 : Id
tx1 =
    ( "eth", "aa01" )


{-| `tx1` as the API serves it after a rename.
-}
tx1Renamed : Id
tx1Renamed =
    ( "eth", "aa01_I7" )


tx2 : Id
tx2 =
    ( "eth", "aa02" )


thing : Id -> DeserializedThing
thing id =
    { id = id, x = 0, y = 0, isStartingPoint = False, index = 0 }


{-| A file with these addresses, txs and annotations.
-}
file : List Id -> List Id -> List ( Id, String ) -> Deserialized
file addresses txs notes =
    { name = "graph"
    , addresses = List.indexedMap (\i id -> thing id |> (\t -> { t | x = toFloat i * 8 })) addresses
    , txs = List.indexedMap (\i id -> thing id |> (\t -> { t | x = 4, y = toFloat i * 3 })) txs
    , annotations = List.map (\( id, label ) -> { id = id, label = label, color = Nothing }) notes
    , aggEdges = []
    }


graphA : Deserialized
graphA =
    file [ sender, receiver ] [ tx1, tx2 ] graphANotes


graphANotes : List ( Id, String )
graphANotes =
    [ ( sender, "A sender" ), ( receiver, "A receiver" ), ( tx1, "A tx1" ), ( tx2, "A tx2" ) ]


graphB : Deserialized
graphB =
    file [ sender, other ] [] [ ( sender, "B sender" ) ]


open : Deserialized -> App -> App
open deserialized =
    App.stepWith (Update.Pathfinder.fromDeserialized Env.updateConfig deserialized)


{-| A tx from `sender` to `receiver`, asked for as the first id and served as the
second.
-}
accountTx : ( Id, Id ) -> Maybe Api.Data.TxAccount
accountTx ( ( _, requested ), ( _, identifier ) ) =
    Json.Decode.decodeString Api.Data.txAccountDecoder Fixture.txAccount
        |> Result.toMaybe
        |> Maybe.map
            (\tx ->
                { tx
                    | network = "eth"
                    , currency = "eth"
                    , txHash = requested
                    , identifier = identifier
                    , fromAddress = Tuple.second sender
                    , toAddress = Tuple.second receiver
                }
            )


{-| The answers to the bulk tx requests among `app`'s effects.
-}
txAnswers : List ( Id, Id ) -> App -> List Msg
txAnswers served app =
    App.effects app
        |> List.filterMap
            (\eff ->
                case eff of
                    ApiEffect (Effect.Api.BulkGetTxEffect _ toMsg) ->
                        served
                            |> List.filterMap
                                (\ids ->
                                    accountTx ids
                                        |> Maybe.map (\tx -> ( tx.txHash, Api.Data.TxTxAccount tx ))
                                )
                            |> toMsg
                            |> Just

                    _ ->
                        Nothing
            )


addressAnswers : App -> List Msg
addressAnswers app =
    App.effects app
        |> List.filterMap
            (\eff ->
                case eff of
                    ApiEffect (Effect.Api.BulkGetAddressEffect { currency, addresses } toMsg) ->
                        Json.Decode.decodeString Api.Data.addressDecoder Fixture.address
                            |> Result.toMaybe
                            |> Maybe.map
                                (\a ->
                                    addresses
                                        |> List.map (\address -> { a | currency = currency, address = address })
                                        |> toMsg
                                )

                    _ ->
                        Nothing
            )


answerTxs : List ( Id, Id ) -> App -> App
answerTxs served app =
    App.steps (txAnswers served app) app


unchanged : List Id -> List ( Id, Id )
unchanged =
    List.map (\id -> ( id, id ))


openedA : App
openedA =
    App.init |> open graphA |> answerTxs (unchanged [ tx1, tx2 ])


deleteSelected : List MultiSelectOptions -> App -> App
deleteSelected selection =
    App.mapModel (\m -> { m | selection = MultiSelect selection })
        >> App.step UserClickedToolbarDeleteIcon


saved : App -> Result Json.Decode.Error Deserialized
saved =
    App.model >> Encode.Pathfinder.encode >> Update.Pathfinder.deserialize


savedNotes : App -> Result Json.Decode.Error (List ( Id, String ))
savedNotes =
    saved >> Result.map (.annotations >> List.map (\{ id, label } -> ( id, label )) >> List.sort)


savedTxs : App -> Result Json.Decode.Error (List Id)
savedTxs =
    saved >> Result.map (.txs >> List.map .id >> List.sort)


notices : App -> List ( String, List String )
notices =
    App.effects
        >> List.filterMap
            (\eff ->
                case eff of
                    ShowNotificationEffect (Notification.Info { message, variables }) ->
                        Just ( message, variables )

                    _ ->
                        Nothing
            )


suite : Test
suite =
    describe "annotations in a saved graph"
        [ test "those of every node on the graph are saved" <|
            \_ ->
                savedNotes openedA
                    |> Expect.equal
                        (Ok [ ( receiver, "A receiver" ), ( sender, "A sender" ), ( tx1, "A tx1" ), ( tx2, "A tx2" ) ])
        , describe "deleted nodes"
            [ test "deleting an address leaves out its annotation and those of the txs going with it" <|
                \_ ->
                    openedA
                        |> deleteSelected [ MSelectedAddress receiver ]
                        |> savedNotes
                        |> Expect.equal (Ok [ ( sender, "A sender" ) ])
            , test "deleting a tx leaves out its annotation" <|
                \_ ->
                    openedA
                        |> deleteSelected [ MSelectedTx tx1 ]
                        |> savedNotes
                        |> Expect.equal (Ok [ ( receiver, "A receiver" ), ( sender, "A sender" ), ( tx2, "A tx2" ) ])
            , test "unchecking a tx in a table leaves out its annotation and that of the address going with it" <|
                \_ ->
                    App.init
                        |> open (file [ sender, receiver ] [ tx1 ] graphANotes)
                        |> answerTxs (unchanged [ tx1 ])
                        |> App.steps
                            (accountTx ( tx1, tx1 )
                                |> Maybe.map (TxDetails.UserClickedTxInSubTxsTable >> TxDetailsMsg >> List.singleton)
                                |> Maybe.withDefault []
                            )
                        |> savedNotes
                        |> Expect.equal (Ok [ ( sender, "A sender" ) ])
            , test "undo brings node and annotation back" <|
                \_ ->
                    openedA
                        |> deleteSelected [ MSelectedAddress receiver ]
                        |> App.step UserClickedUndo
                        |> savedNotes
                        |> Expect.equal (savedNotes openedA)
            ]
        , describe "another graph opened in the same tab"
            [ test "holds only its own annotations, also for an address on both" <|
                \_ ->
                    openedA
                        |> open graphB
                        |> savedNotes
                        |> Expect.equal (Ok [ ( sender, "B sender" ) ])
            , test "an address on both without an annotation in the new file has none" <|
                \_ ->
                    openedA
                        |> open (file [ sender ] [] [])
                        |> savedNotes
                        |> Expect.equal (Ok [])
            , test "answers still due for the first graph are dropped" <|
                \_ ->
                    let
                        loadingA =
                            App.init |> open graphA

                        late =
                            txAnswers (unchanged [ tx1, tx2 ]) loadingA ++ addressAnswers loadingA

                        after =
                            loadingA |> open graphB |> App.steps late
                    in
                    ( List.length late
                    , (App.model after).network |> (\nw -> ( Dict.keys nw.addresses, Dict.keys nw.txs ))
                    )
                        |> Expect.equal ( 2, ( [ other, sender ], [] ) )
            ]
        , describe "a tx the API serves under another id"
            [ test "keeps its annotation under the new id" <|
                \_ ->
                    App.init
                        |> open graphA
                        |> answerTxs [ ( tx1, tx1Renamed ), ( tx2, tx2 ) ]
                        |> Expect.all
                            [ savedTxs >> Expect.equal (Ok [ tx1Renamed, tx2 ])
                            , savedNotes
                                >> Expect.equal
                                    (Ok [ ( receiver, "A receiver" ), ( sender, "A sender" ), ( tx1Renamed, "A tx1" ), ( tx2, "A tx2" ) ])
                            ]
            , test "gets back an annotation an older file left under the old id" <|
                \_ ->
                    App.init
                        |> open (file [ sender ] [ tx1Renamed ] [ ( tx1, "old" ) ])
                        |> savedNotes
                        |> Expect.equal (Ok [ ( tx1Renamed, "old" ) ])
            , test "but not in place of its own" <|
                \_ ->
                    App.init
                        |> open (file [ sender ] [ tx1Renamed ] [ ( tx1, "old" ), ( tx1Renamed, "own" ) ])
                        |> savedNotes
                        |> Expect.equal (Ok [ ( tx1Renamed, "own" ) ])
            , test "nor when it could belong to several txs" <|
                \_ ->
                    App.init
                        |> open (file [ sender ] [ tx1Renamed, ( "eth", "aa01_I8" ) ] [ ( tx1, "old" ) ])
                        |> savedNotes
                        |> Expect.equal (Ok [])
            ]
        , describe "txs that are not loaded"
            [ test "are saved with their annotations while the request is out" <|
                \_ ->
                    App.init
                        |> open graphA
                        |> saved
                        |> Result.map (\d -> ( List.map .id d.txs, List.map (\t -> ( t.x, t.y )) d.txs, List.length d.annotations ))
                        |> Expect.equal (Ok ( [ tx1, tx2 ], [ ( 4, 0 ), ( 4, 3 ) ], 4 ))
            , test "are saved when the answer leaves them out, and a notice counts them" <|
                \_ ->
                    App.init
                        |> open graphA
                        |> answerTxs (unchanged [ tx1 ])
                        |> Expect.all
                            [ savedTxs >> Expect.equal (Ok [ tx1, tx2 ])
                            , savedNotes >> Expect.equal (savedNotes openedA)
                            , notices >> Expect.equal [ ( "gs-file-txs-not-loaded", [ "1" ] ) ]
                            ]
            , test "a full answer saves each tx once and shows no notice" <|
                \_ ->
                    openedA
                        |> Expect.all
                            [ savedTxs >> Expect.equal (Ok [ tx1, tx2 ])
                            , notices >> Expect.equal []
                            ]
            , test "a tx deleted after it was loaded does not come back" <|
                \_ ->
                    openedA
                        |> deleteSelected [ MSelectedTx tx1 ]
                        |> savedTxs
                        |> Expect.equal (Ok [ tx2 ])
            ]
        ]
