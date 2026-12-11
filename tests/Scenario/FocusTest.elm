module Scenario.FocusTest exposing (suite)

{-| Focus mode from the toolbar: the Focus button next to Annotate starts it
on the selection and ends it again, like F. The chip names what is in focus,
in the one status row with the filter chips; its "Clear all" leaves focus and
resets the filters.
-}

import Expect
import Html.Attributes
import Model.Pathfinder.Selection exposing (Selection(..))
import Msg.Pathfinder exposing (Msg(..))
import Msg.Pathfinder.GraphFilter as GraphFilterMsg
import RecordSetter exposing (s_network, s_selection)
import Support.App as App exposing (App)
import Support.GraphFilterFixture exposing (addr, chain)
import Test exposing (Test, describe, test)
import Test.Html.Event as Event
import Test.Html.Query as Query
import Test.Html.Selector as Selector exposing (Selector)


graph : App
graph =
    App.init
        |> App.mapModel (s_network chain)
        |> App.step NoOp


withSelection : App
withSelection =
    graph
        |> App.mapModel (s_selection (SelectedAddress (addr "b")))
        |> App.step NoOp


byTestId : String -> Selector
byTestId =
    Html.Attributes.attribute "data-testid" >> Selector.attribute


focusOn : App -> Bool
focusOn =
    App.model >> .focus >> (/=) Nothing


clickToolbarFocus : App -> App
clickToolbarFocus app =
    case
        App.html app
            |> Query.find [ byTestId "gs-toolbar-focus" ]
            |> Event.simulate Event.click
            |> Event.toResult
    of
        Ok msg ->
            App.step msg app

        Err _ ->
            app


suite : Test
suite =
    describe "focus mode"
        [ test "the toolbar button starts focus on the selection" <|
            \_ ->
                withSelection
                    |> clickToolbarFocus
                    |> App.model
                    |> .focus
                    |> Maybe.map .anchors
                    |> Expect.equal (Just [ addr "b" ])
        , test "a second click on the same selection leaves it" <|
            \_ ->
                withSelection
                    |> clickToolbarFocus
                    |> clickToolbarFocus
                    |> focusOn
                    |> Expect.equal False
        , test "with nothing selected the button does nothing" <|
            \_ ->
                graph
                    |> App.html
                    |> Query.find [ byTestId "gs-toolbar-focus" ]
                    |> Event.simulate Event.click
                    |> Event.toResult
                    |> Result.toMaybe
                    |> Expect.equal Nothing
        , test "the tooltip names the key" <|
            \_ ->
                graph
                    |> App.html
                    |> Query.find [ byTestId "gs-toolbar-focus" ]
                    |> Query.has [ Selector.attribute (Html.Attributes.title "Focus (F)") ]
        , test "while focus is on, a chip shows it" <|
            \_ ->
                withSelection
                    |> clickToolbarFocus
                    |> App.html
                    |> Query.findAll [ byTestId "gs-focus-chip" ]
                    |> Query.count (Expect.equal 1)
        , test "focus and filters share one status row" <|
            \_ ->
                withSelection
                    |> clickToolbarFocus
                    |> App.step (GraphFilterMsg GraphFilterMsg.UserToggledHideTiny)
                    |> App.html
                    |> Query.findAll [ byTestId "gs-filter-status" ]
                    |> Expect.all
                        [ Query.count (Expect.equal 1)
                        , Query.first >> Query.has [ byTestId "gs-focus-chip" ]
                        , Query.first >> Query.has [ byTestId "gs-filter-chip" ]
                        ]
        , test "Clear all leaves focus and resets the filters" <|
            \_ ->
                withSelection
                    |> clickToolbarFocus
                    |> App.step (GraphFilterMsg GraphFilterMsg.UserToggledHideTiny)
                    |> App.step UserClickedClearAll
                    |> Expect.all
                        [ focusOn >> Expect.equal False
                        , App.model >> .graphFilter >> .hideTiny >> Expect.equal False
                        , App.html >> Query.findAll [ byTestId "gs-filter-status" ] >> Query.count (Expect.equal 0)
                        ]
        , test "the time-order switch sits in the focus chip and has a tooltip" <|
            \_ ->
                withSelection
                    |> clickToolbarFocus
                    |> App.html
                    |> Query.find [ byTestId "gs-focus-chip" ]
                    |> Query.find [ byTestId "gs-focus-after-arrival" ]
                    |> Query.has [ Selector.attribute (Html.Attributes.title "focus-time-order-hint") ]
        , test "clicking the time-order switch turns time order on" <|
            \_ ->
                case
                    withSelection
                        |> clickToolbarFocus
                        |> App.html
                        |> Query.find [ byTestId "gs-focus-after-arrival" ]
                        |> Event.simulate Event.click
                        |> Event.toResult
                of
                    Ok m ->
                        withSelection
                            |> clickToolbarFocus
                            |> App.step m
                            |> App.model
                            |> .focus
                            |> Maybe.map .afterArrival
                            |> Expect.equal (Just True)

                    Err e ->
                        Expect.fail e
        , test "the x on the focus chip leaves focus" <|
            \_ ->
                withSelection
                    |> clickToolbarFocus
                    |> App.step UserClickedExitFocus
                    |> Expect.all
                        [ focusOn >> Expect.equal False
                        , App.html >> Query.findAll [ byTestId "gs-focus-chip" ] >> Query.count (Expect.equal 0)
                        ]
        ]
