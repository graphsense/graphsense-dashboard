module Update.Pathfinder.GraphFilterTest exposing (suite)

import Expect
import Model.Pathfinder.GraphFilter as GraphFilter exposing (Model, Period, StripPoint, TimeMode(..))
import Msg.Pathfinder.GraphFilter exposing (Msg(..))
import Support.GraphFilterFixture exposing (day)
import Test exposing (Test, describe, test)
import Time
import Update.Pathfinder.GraphFilter as Update


run : List Msg -> Model
run =
    List.foldl (Update.update Time.utc) GraphFilter.init


{-| Whole days, as the strip and the date fields produce them.
-}
days : Int -> Int -> Period
days from until =
    { from = Time.millisToPosix (day from * 1000)
    , until = Time.millisToPosix (day (until + 1) * 1000 - 1)
    }


start : Int -> Time.Posix
start d =
    Time.millisToPosix (day d * 1000)


{-| The left half of day `d` on the strip (its start is the edge a drag
snaps to), with the bar a click there picks.
-}
leftOf : Int -> Maybe Int -> StripPoint
leftOf d nearest =
    { nearest = Maybe.map (\n -> days n n) nearest, edge = start d, slot = days d d }


{-| The right half of day `d` (its end is the edge).
-}
rightOf : Int -> Maybe Int -> StripPoint
rightOf d nearest =
    { nearest = Maybe.map (\n -> days n n) nearest, edge = start (d + 1), slot = days d d }


{-| A half of the fold between the bars of days `before` and `after`: a fold
has only its two sides.
-}
fold : Int -> Int -> Bool -> StripPoint
fold before after rightSide =
    { nearest = Nothing
    , edge =
        if rightSide then
            start after

        else
            start (before + 1)
    , slot = { from = start (before + 1), until = Time.millisToPosix (day after * 1000 - 1) }
    }


{-| Bars on these days.
-}
press : List Int -> StripPoint -> Msg
press barDays =
    UserPressedStrip (List.map (\d -> days d d) barDays) noGeometry


{-| A press without page geometry: the drag follows only the strip's own
mouse events.
-}
noGeometry : GraphFilter.StripGeometry
noGeometry =
    { left = 0, zones = [] }


{-| A strip at page x 100 with days 10 to 20, 10 px each: the left half of a
day points at its start, the right half at its end.
-}
geometry : GraphFilter.StripGeometry
geometry =
    { left = 100
    , zones =
        List.range 10 20
            |> List.concatMap
                (\d ->
                    let
                        x =
                            toFloat (d - 10) * 10
                    in
                    [ ( x, x + 5, leftOf d (Just d) ), ( x + 5, x + 10, rightOf d (Just d) ) ]
                )
    }


{-| A grab on an end line of the picked range: `otherEnd` (a day start)
stays.
-}
grab : Int -> Msg
grab otherEnd =
    UserGrabbedStripEdge (List.map (\d -> days d d) bars) geometry { nearest = Nothing, edge = start otherEnd, slot = days 12 15 }


bars : List Int
bars =
    [ 10, 12, 15, 18, 20 ]


expectTime : TimeMode -> Maybe Period -> Model -> Expect.Expectation
expectTime mode period model =
    ( model.timeMode, model.period ) |> Expect.equal ( mode, period )


suite : Test
suite =
    describe "Update.Pathfinder.GraphFilter (time)"
        [ test "a typed day picks that whole day" <|
            \_ -> run [ UserChangedDay "1970-01-11" ] |> expectTime OneDay (Just (days 10 10))
        , test "from and until make a range of whole days" <|
            \_ ->
                run [ UserChoseTimeMode DateRange, UserChangedFrom "1970-01-11", UserChangedUntil "1970-01-21" ]
                    |> expectTime DateRange (Just (days 10 20))
        , test "an until before the from swaps them" <|
            \_ ->
                run [ UserChangedFrom "1970-01-21", UserChangedUntil "1970-01-11" ]
                    |> expectTime DateRange (Just (days 10 20))
        , test "a click on a strip bar picks its day" <|
            \_ ->
                run [ press bars (leftOf 10 (Just 10)), UserReleasedStrip ]
                    |> Expect.all
                        [ expectTime OneDay (Just (days 10 10))
                        , .stripDrag >> Expect.equal Nothing
                        ]
        , test "a click on a bar of several days picks that range" <|
            \_ ->
                run [ press bars { nearest = Just (days 10 12), edge = start 10, slot = days 10 12 }, UserReleasedStrip ]
                    |> expectTime DateRange (Just (days 10 12))
        , test "a drag snaps to slot edges and picks the range between, either way" <|
            \_ ->
                Expect.all
                    [ \_ -> run [ press bars (rightOf 20 (Just 20)), UserEnteredStrip (leftOf 15 (Just 15)), UserEnteredStrip (leftOf 12 (Just 12)), UserReleasedStrip ] |> expectTime DateRange (Just (days 12 20))
                    , \_ -> run [ press bars (leftOf 12 (Just 12)), UserEnteredStrip (rightOf 20 (Just 20)), UserReleasedStrip ] |> expectTime DateRange (Just (days 12 20))
                    ]
                    ()
        , test "while dragging the range is shown, not applied" <|
            \_ ->
                run [ press bars (leftOf 12 (Just 12)), UserEnteredStrip (rightOf 15 (Just 15)) ]
                    |> Expect.all
                        [ expectTime AnyTime Nothing
                        , .stripDrag >> Maybe.andThen .range >> Expect.equal (Just (days 12 15))
                        ]
        , test "a drag from and to empty days keeps exactly that range, no snapping to bars" <|
            \_ ->
                run [ press [ 12, 16 ] (leftOf 11 (Just 12)), UserEnteredStrip (rightOf 13 (Just 12)), UserReleasedStrip ]
                    |> expectTime DateRange (Just (days 11 13))
        , test "a drag over no bars changes nothing" <|
            \_ ->
                run [ UserChangedDay "1970-01-21", press [ 12, 16 ] (leftOf 13 (Just 12)), UserEnteredStrip (rightOf 15 (Just 16)), UserReleasedStrip ]
                    |> Expect.all
                        [ expectTime OneDay (Just (days 20 20))
                        , .stripDrag >> Expect.equal Nothing
                        ]
        , test "moving over the strip without pressing picks nothing" <|
            \_ -> run [ UserEnteredStrip (leftOf 12 (Just 12)) ] |> expectTime AnyTime Nothing
        , test "a press released off the strip without moving is a click" <|
            \_ ->
                run [ press bars (leftOf 10 (Just 10)), UserLeftStrip Nothing, UserReleasedStrip ]
                    |> expectTime OneDay (Just (days 10 10))
        , test "leaving the strip does not end a drag" <|
            \_ ->
                run [ press bars (leftOf 12 (Just 12)), UserLeftStrip Nothing, UserEnteredStrip (rightOf 15 (Just 15)), UserReleasedStrip ]
                    |> expectTime DateRange (Just (days 12 15))
        , test "leaving past the strip's end reaches that end" <|
            \_ ->
                run [ press bars (leftOf 12 (Just 12)), UserEnteredStrip (rightOf 14 (Just 15)), UserLeftStrip (Just (rightOf 20 (Just 20))), UserReleasedStrip ]
                    |> expectTime DateRange (Just (days 12 20))
        , test "a fold snaps to one of its two sides, either way" <|
            \_ ->
                Expect.all
                    [ \_ -> run [ press [ 10, 40 ] (leftOf 10 (Just 10)), UserEnteredStrip (fold 12 40 True), UserReleasedStrip ] |> expectTime DateRange (Just (days 10 39))
                    , \_ -> run [ press [ 10, 50 ] (rightOf 50 (Just 50)), UserEnteredStrip (fold 12 40 False), UserReleasedStrip ] |> expectTime DateRange (Just (days 13 50))
                    ]
                    ()
        , test "a drag only inside a fold holds no bar and changes nothing" <|
            \_ ->
                run [ press [ 12, 40 ] (fold 12 40 False), UserEnteredStrip (fold 12 40 True), UserReleasedStrip ]
                    |> expectTime AnyTime Nothing
        , test "back on the edge it started from, the drag picks the slot under the pointer" <|
            \_ ->
                run [ press bars (leftOf 15 (Just 15)), UserEnteredStrip (rightOf 18 (Just 18)), UserEnteredStrip (leftOf 15 (Just 15)), UserReleasedStrip ]
                    |> expectTime DateRange (Just (days 15 15))
        , test "with a range picked, a click on the strip clears it" <|
            \_ ->
                run [ UserChangedFrom "1970-01-11", UserChangedUntil "1970-01-21", press bars (leftOf 15 (Just 15)), UserReleasedStrip ]
                    |> Expect.all
                        [ expectTime AnyTime Nothing
                        , .stripDrag >> Expect.equal Nothing
                        ]
        , test "with one day picked, a click picks another bar (Adva's prototype)" <|
            \_ ->
                run [ UserChangedDay "1970-01-11", press bars (leftOf 15 (Just 15)), UserReleasedStrip ]
                    |> expectTime OneDay (Just (days 15 15))
        , test "a click on an empty day picks the nearest bar, never the empty day" <|
            \_ ->
                run [ press [ 12, 16 ] (rightOf 13 (Just 12)), UserReleasedStrip ]
                    |> expectTime OneDay (Just (days 12 12))
        , test "a click on a strip without bars picks nothing" <|
            \_ ->
                run [ press [] (leftOf 13 Nothing), UserReleasedStrip ]
                    |> expectTime AnyTime Nothing
        , test "hovering a slot outlines its nearest bar, pressing hides it" <|
            \_ ->
                run [ UserEnteredStrip (leftOf 13 (Just 12)) ]
                    |> Expect.all
                        [ .stripHover >> Expect.equal (Just (days 12 12))
                        , Update.update Time.utc (press [ 12 ] (leftOf 13 (Just 12))) >> .stripHover >> Expect.equal Nothing
                        , Update.update Time.utc (UserLeftStrip Nothing) >> .stripHover >> Expect.equal Nothing
                        ]
        , test "hovering a fold remembers it, so only the fold's tooltip shows (round 02)" <|
            \_ ->
                run [ UserEnteredStrip (fold 12 40 False) ]
                    |> Expect.all
                        [ .stripHoverSlot >> Expect.equal (Just (fold 12 40 False).slot)
                        , Update.update Time.utc (press [ 12, 40 ] (fold 12 40 False)) >> .stripHoverSlot >> Expect.equal Nothing
                        , Update.update Time.utc (UserLeftStrip Nothing) >> .stripHoverSlot >> Expect.equal Nothing
                        ]
        , test "with a period picked, a drag picks a new one" <|
            \_ ->
                run [ UserChangedDay "1970-01-11", press bars (leftOf 15 (Just 15)), UserEnteredStrip (rightOf 18 (Just 18)), UserReleasedStrip ]
                    |> expectTime DateRange (Just (days 15 18))
        , test "dragging the end line moves only the end" <|
            \_ ->
                run [ press bars (leftOf 12 (Just 12)), UserEnteredStrip (rightOf 15 (Just 15)), UserReleasedStrip, grab 12, UserMovedStripPointer 187, UserReleasedStrip ]
                    |> expectTime DateRange (Just (days 12 18))
        , test "dragging the start line moves only the start" <|
            \_ ->
                run [ press bars (leftOf 12 (Just 12)), UserEnteredStrip (rightOf 15 (Just 15)), UserReleasedStrip, grab 16, UserMovedStripPointer 112, UserReleasedStrip ]
                    |> expectTime DateRange (Just (days 11 15))
        , test "an end line grabbed and let go without moving changes nothing" <|
            \_ ->
                run [ press bars (leftOf 12 (Just 12)), UserEnteredStrip (rightOf 15 (Just 15)), UserReleasedStrip, grab 12, UserReleasedStrip ]
                    |> expectTime DateRange (Just (days 12 15))
        , test "a drag follows the pointer off the strip by its x" <|
            \_ ->
                run [ UserPressedStrip (List.map (\d -> days d d) bars) geometry (leftOf 12 (Just 12)), UserMovedStripPointer 157, UserReleasedStrip ]
                    |> expectTime DateRange (Just (days 12 15))
        , test "past the strip's right end a drag reaches the last day" <|
            \_ ->
                run [ UserPressedStrip (List.map (\d -> days d d) bars) geometry (leftOf 12 (Just 12)), UserMovedStripPointer 1000, UserReleasedStrip ]
                    |> expectTime DateRange (Just (days 12 20))
        , test "past the strip's left end a drag reaches the first day" <|
            \_ ->
                run [ UserPressedStrip (List.map (\d -> days d d) bars) geometry (rightOf 15 (Just 15)), UserMovedStripPointer 0, UserReleasedStrip ]
                    |> expectTime DateRange (Just (days 10 15))
        , test "leaving the strip without a drag picks nothing" <|
            \_ -> run [ UserLeftStrip (Just (rightOf 20 (Just 20))) ] |> expectTime AnyTime Nothing
        , test "one day keeps the first day of a range" <|
            \_ ->
                run [ UserChangedFrom "1970-01-11", UserChangedUntil "1970-01-21", UserChoseTimeMode OneDay ]
                    |> expectTime OneDay (Just (days 10 10))
        , test "any time drops the period" <|
            \_ ->
                run [ UserChangedDay "1970-01-11", UserChoseTimeMode AnyTime ]
                    |> expectTime AnyTime Nothing
        , test "removing the time chip goes back to any time" <|
            \_ ->
                run [ UserChangedDay "1970-01-11", UserChangedPeriod Nothing ]
                    |> expectTime AnyTime Nothing
        , test "reset goes back to any time" <|
            \_ ->
                run [ UserChangedFrom "1970-01-11", UserChangedUntil "1970-01-21", UserClickedReset ]
                    |> expectTime AnyTime Nothing
        , test "a half-typed date changes nothing" <|
            \_ -> run [ UserChangedDay "1970-01-11", UserChangedDay "1970-0" ] |> expectTime OneDay (Just (days 10 10))
        ]
