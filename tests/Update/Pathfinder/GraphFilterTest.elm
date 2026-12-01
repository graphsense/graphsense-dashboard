module Update.Pathfinder.GraphFilterTest exposing (suite)

import Expect
import Model.Pathfinder.GraphFilter as GraphFilter exposing (Model, Period, TimeMode(..))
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


{-| A slot with a bar on it.
-}
bar : Period -> GraphFilter.StripSlot
bar =
    GraphFilter.barSlot


{-| An empty day `d`, its nearest bar, the first bar at or after it and the
last at or before it (days with a bar).
-}
empty : Int -> Maybe Int -> Maybe Int -> Maybe Int -> GraphFilter.StripSlot
empty d nearest before after =
    { period = days d d
    , nearest = Maybe.map (\n -> days n n) nearest
    , atOrBefore = Maybe.map (\n -> days n n) before
    , atOrAfter = Maybe.map (\n -> days n n) after
    }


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
                run [ UserPressedStripBucket (bar (days 10 10)), UserReleasedStripBucket (bar (days 10 10)) ]
                    |> Expect.all
                        [ expectTime OneDay (Just (days 10 10))
                        , .stripDrag >> Expect.equal Nothing
                        ]
        , test "a click on a bar of several days picks that range" <|
            \_ ->
                run [ UserPressedStripBucket (bar (days 10 12)), UserReleasedStripBucket (bar (days 10 12)) ]
                    |> expectTime DateRange (Just (days 10 12))
        , test "a drag over the strip picks the period between, either way" <|
            \_ ->
                run
                    [ UserPressedStripBucket (bar (days 20 20))
                    , UserEnteredStripBucket (bar (days 15 15))
                    , UserEnteredStripBucket (bar (days 12 12))
                    , UserReleasedStripBucket (bar (days 12 12))
                    ]
                    |> expectTime DateRange (Just (days 12 20))
        , test "moving over the strip without pressing picks nothing" <|
            \_ -> run [ UserEnteredStripBucket (bar (days 12 12)) ] |> expectTime AnyTime Nothing
        , test "a press picks its bar at once, a release off the strip keeps it" <|
            \_ ->
                run [ UserPressedStripBucket (bar (days 10 10)), UserReleasedOffStrip ]
                    |> Expect.all
                        [ expectTime OneDay (Just (days 10 10))
                        , .stripDrag >> Expect.equal Nothing
                        ]
        , test "leaving the strip does not end a drag" <|
            \_ ->
                run [ UserPressedStripBucket (bar (days 12 12)), UserLeftStrip Nothing, UserEnteredStripBucket (bar (days 15 15)) ]
                    |> expectTime DateRange (Just (days 12 15))
        , test "leaving past the strip's end reaches that end, and a release anywhere keeps it" <|
            \_ ->
                run [ UserPressedStripBucket (bar (days 12 12)), UserEnteredStripBucket (bar (days 14 14)), UserLeftStrip (Just (bar (days 20 20))), UserReleasedOffStrip ]
                    |> Expect.all
                        [ expectTime DateRange (Just (days 12 20))
                        , .stripDrag >> Expect.equal Nothing
                        ]
        , test "over a fold the drag reaches the bar on its near side, either way" <|
            \_ ->
                Expect.all
                    [ \_ ->
                        run [ UserPressedStripBucket (bar (days 10 10)), UserEnteredStripFold (days 12 12) (days 40 40) ]
                            |> expectTime DateRange (Just (days 10 12))
                    , \_ ->
                        run [ UserPressedStripBucket (bar (days 50 50)), UserEnteredStripFold (days 12 12) (days 40 40) ]
                            |> expectTime DateRange (Just (days 40 50))
                    ]
                    ()
        , test "a fold next to the bar it started on picks only that bar" <|
            \_ ->
                run [ UserPressedStripBucket (bar (days 12 12)), UserEnteredStripFold (days 12 12) (days 40 40) ]
                    |> expectTime OneDay (Just (days 12 12))
        , test "back on the bar it started on, only that bar is picked" <|
            \_ ->
                run [ UserPressedStripBucket (bar (days 10 10)), UserEnteredStripBucket (bar (days 15 15)), UserEnteredStripBucket (bar (days 10 10)) ]
                    |> expectTime OneDay (Just (days 10 10))
        , test "with a range picked, a click on the strip clears it" <|
            \_ ->
                run [ UserChangedFrom "1970-01-11", UserChangedUntil "1970-01-21", UserPressedStripBucket (bar (days 15 15)), UserReleasedStripBucket (bar (days 15 15)) ]
                    |> Expect.all
                        [ expectTime AnyTime Nothing
                        , .stripDrag >> Expect.equal Nothing
                        ]
        , test "with one day picked, a click picks another bar (Adva's prototype)" <|
            \_ ->
                run [ UserChangedDay "1970-01-11", UserPressedStripBucket (bar (days 15 15)), UserReleasedStripBucket (bar (days 15 15)) ]
                    |> expectTime OneDay (Just (days 15 15))
        , test "a click on an empty day picks the nearest bar, never the empty day" <|
            \_ ->
                run [ UserPressedStripBucket (empty 13 (Just 12) (Just 12) (Just 16)), UserReleasedStripBucket (empty 13 (Just 12) (Just 12) (Just 16)) ]
                    |> expectTime OneDay (Just (days 12 12))
        , test "a click on a strip without bars picks nothing" <|
            \_ ->
                run [ UserPressedStripBucket (empty 13 Nothing Nothing Nothing), UserReleasedStripBucket (empty 13 Nothing Nothing Nothing) ]
                    |> expectTime AnyTime Nothing
        , test "a drag from and to empty days snaps to the bars inside" <|
            \_ ->
                -- bars on days 12, 16 and 20; dragged from 13 to 19
                run
                    [ UserPressedStripBucket (empty 13 (Just 12) (Just 12) (Just 16))
                    , UserEnteredStripBucket (empty 19 (Just 20) (Just 16) (Just 20))
                    , UserReleasedStripBucket (empty 19 (Just 20) (Just 16) (Just 20))
                    ]
                    |> expectTime DateRange (Just (days 16 16))
        , test "a drag over no bars goes back to the filter before the press" <|
            \_ ->
                -- bars on days 12 and 16; a day picked, then dragged from 13 to 15
                run
                    [ UserChangedDay "1970-01-21"
                    , UserPressedStripBucket (empty 13 (Just 12) (Just 12) (Just 16))
                    , UserEnteredStripBucket (empty 15 (Just 16) (Just 12) (Just 16))
                    , UserReleasedStripBucket (empty 15 (Just 16) (Just 12) (Just 16))
                    ]
                    |> expectTime OneDay (Just (days 20 20))
        , test "hovering a slot outlines its nearest bar, pressing hides it" <|
            \_ ->
                run [ UserEnteredStripBucket (empty 13 (Just 12) (Just 12) (Just 16)) ]
                    |> Expect.all
                        [ .stripHover >> Expect.equal (Just (days 12 12))
                        , Update.update Time.utc (UserPressedStripBucket (empty 13 (Just 12) (Just 12) (Just 16))) >> .stripHover >> Expect.equal Nothing
                        , Update.update Time.utc (UserLeftStrip Nothing) >> .stripHover >> Expect.equal Nothing
                        ]
        , test "with a period picked, a drag picks a new one" <|
            \_ ->
                run [ UserChangedDay "1970-01-11", UserPressedStripBucket (bar (days 15 15)), UserEnteredStripBucket (bar (days 18 18)), UserReleasedOffStrip ]
                    |> expectTime DateRange (Just (days 15 18))
        , test "with a period picked, a drag back to its start bar picks that bar" <|
            \_ ->
                run [ UserChangedDay "1970-01-11", UserPressedStripBucket (bar (days 15 15)), UserEnteredStripBucket (bar (days 18 18)), UserEnteredStripBucket (bar (days 15 15)), UserReleasedStripBucket (bar (days 15 15)) ]
                    |> expectTime OneDay (Just (days 15 15))
        , test "leaving the strip without a drag picks nothing" <|
            \_ -> run [ UserLeftStrip (Just (bar (days 20 20))) ] |> expectTime AnyTime Nothing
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
