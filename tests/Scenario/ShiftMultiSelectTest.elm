module Scenario.ShiftMultiSelectTest exposing (suite)

{-| Shift+click adds to the selection like Ctrl/Cmd+click: users coming from
other tools expect Shift (design review 2026-12-10).
-}

import Expect
import Json.Decode
import Model.Pathfinder.Id as Id
import Model.Pathfinder.Selection exposing (MultiSelectOptions(..), Selection(..))
import Msg.Pathfinder exposing (Msg(..))
import RecordSetter exposing (s_network)
import Sub.Pathfinder
import Support.App as App exposing (App)
import Support.GraphFilterFixture exposing (addr, chain)
import Test exposing (Test, describe, test)


graph : App
graph =
    App.init
        |> App.mapModel (s_network chain)
        |> App.step NoOp


{-| The selected addresses, in a fixed order.
-}
selected : App -> List String
selected app =
    (case (App.model app).selection of
        MultiSelect opts ->
            List.filterMap
                (\o ->
                    case o of
                        MSelectedAddress a ->
                            Just a

                        MSelectedTx _ ->
                            Nothing
                )
                opts

        SelectedAddress a ->
            [ a ]

        _ ->
            []
    )
        |> List.map Id.id
        |> List.sort


suite : Test
suite =
    describe "Shift+click multi-select"
        [ test "Shift+click on two addresses selects both" <|
            \_ ->
                graph
                    |> App.steps [ UserPressedShiftKey, UserClickedAddress (addr "a"), UserClickedAddress (addr "b") ]
                    |> selected
                    |> Expect.equal [ Id.id (addr "a"), Id.id (addr "b") ]
        , test "it works like Ctrl+click" <|
            \_ ->
                graph
                    |> App.steps [ UserPressedModKey, UserClickedAddress (addr "a"), UserClickedAddress (addr "b") ]
                    |> selected
                    |> Expect.equal
                        (graph
                            |> App.steps [ UserPressedShiftKey, UserClickedAddress (addr "a"), UserClickedAddress (addr "b") ]
                            |> selected
                        )
        , test "Shift+click on a selected address takes it out again" <|
            \_ ->
                graph
                    |> App.steps [ UserPressedShiftKey, UserClickedAddress (addr "a"), UserClickedAddress (addr "b"), UserClickedAddress (addr "a") ]
                    |> selected
                    |> Expect.equal [ Id.id (addr "b") ]
        , test "after Shift is released a click no longer adds" <|
            \_ ->
                graph
                    |> App.steps [ UserPressedShiftKey, UserClickedAddress (addr "a"), UserClickedAddress (addr "b"), UserReleasedShiftKey, UserClickedAddress (addr "c") ]
                    |> selected
                    |> List.member (Id.id (addr "c"))
                    |> Expect.equal False
        , test "a mouse event without Shift ends it" <|
            \_ ->
                """{"shiftKey":false}"""
                    |> Json.Decode.decodeString Sub.Pathfinder.shiftLiftedDecoder
                    |> Expect.equal (Ok UserReleasedShiftKey)
        , test "a mouse event with Shift keeps it" <|
            \_ ->
                """{"shiftKey":true}"""
                    |> Json.Decode.decodeString Sub.Pathfinder.shiftLiftedDecoder
                    |> Result.toMaybe
                    |> Expect.equal Nothing
        ]
