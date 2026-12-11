module Update.Pathfinder.GraphFilter exposing (update)

import Model.Pathfinder.GraphFilter as GraphFilter exposing (Model, Period, StripPoint, TimeMode(..))
import Msg.Pathfinder.GraphFilter exposing (Msg(..))
import Set
import Time


{-| `zone` is the one dates are shown in (local time, or UTC per the display
settings): a day picked or typed is that day there.
-}
update : Time.Zone -> Msg -> Model -> Model
update zone msg model =
    case msg of
        UserClickedToggleFilter ->
            -- the popover itself is a toolbar hovercard, see Update.Pathfinder
            model

        UserClickedCloseFilter ->
            { model | editingLimit = False }

        UserClickedChangeLimit ->
            { model | editingLimit = True }

        UserClickedLimitDone ->
            { model | editingLimit = False }

        UserClickedClearAssets ->
            { model | excludedAssets = GraphFilter.init.excludedAssets, lastAssetNudge = 0 }

        UserClickedLastAsset ->
            { model | lastAssetNudge = model.lastAssetNudge + 1 }

        UserToggledHideTiny ->
            { model | hideTiny = not model.hideTiny }

        UserChangedLimit limit ->
            { model | limit = max 0 limit }

        UserToggledAsset asset ->
            let
                a =
                    String.toLower asset
            in
            { model
                | lastAssetNudge = 0
                , excludedAssets =
                    if Set.member a model.excludedAssets then
                        Set.remove a model.excludedAssets

                    else
                        Set.insert a model.excludedAssets
            }

        UserChangedPeriod period ->
            { model
                | period = period
                , timeMode =
                    if period == Nothing then
                        AnyTime

                    else
                        model.timeMode
            }

        UserChoseTimeMode mode ->
            case mode of
                AnyTime ->
                    { model | timeMode = AnyTime, period = Nothing }

                OneDay ->
                    { model
                        | timeMode = OneDay
                        , period = model.period |> Maybe.map (.from >> GraphFilter.dayBounds zone)
                    }

                DateRange ->
                    { model | timeMode = DateRange }

        UserChangedDay str ->
            case GraphFilter.fromDateString zone str of
                Just day ->
                    { model | timeMode = OneDay, period = Just (GraphFilter.dayBounds zone day) }

                Nothing ->
                    model

        UserChangedFrom str ->
            GraphFilter.fromDateString zone str
                |> Maybe.map
                    (\from ->
                        { model
                            | timeMode = DateRange
                            , period =
                                Just
                                    (span zone
                                        from
                                        (model.period |> Maybe.map .until |> Maybe.withDefault from)
                                    )
                        }
                    )
                |> Maybe.withDefault model

        UserChangedUntil str ->
            GraphFilter.fromDateString zone str
                |> Maybe.map
                    (\until ->
                        { model
                            | timeMode = DateRange
                            , period =
                                Just
                                    (span zone
                                        (model.period |> Maybe.map .from |> Maybe.withDefault until)
                                        until
                                    )
                        }
                    )
                |> Maybe.withDefault model

        UserPressedStrip bars geometry point ->
            { model
                | stripHover = Nothing
                , stripHoverSlot = Nothing
                , stripDrag = Just { anchor = point, bars = bars, range = Nothing, endGrab = False, geometry = geometry }
            }

        UserGrabbedStripEdge bars geometry otherEnd ->
            { model
                | stripHover = Nothing
                , stripHoverSlot = Nothing
                , stripDrag = Just { anchor = otherEnd, bars = bars, range = Nothing, endGrab = True, geometry = geometry }
            }

        UserMovedStripPointer x ->
            case model.stripDrag of
                Just drag ->
                    case GraphFilter.stripPointAt drag.geometry x of
                        Just point ->
                            { model | stripDrag = Just (dragTo point drag) }

                        Nothing ->
                            model

                Nothing ->
                    model

        UserEnteredStrip point ->
            case model.stripDrag of
                Just drag ->
                    { model | stripDrag = Just (dragTo point drag) }

                Nothing ->
                    { model | stripHover = point.nearest, stripHoverSlot = Just point.slot }

        UserLeftStrip end ->
            -- the drag goes on; past an end of the strip it reaches that end
            case ( model.stripDrag, end ) of
                ( Just drag, Just point ) ->
                    { model | stripDrag = Just (dragTo point drag), stripHover = Nothing, stripHoverSlot = Nothing }

                _ ->
                    { model | stripHover = Nothing, stripHoverSlot = Nothing }

        UserReleasedStrip ->
            release zone model

        UserToggledShowHidden ->
            { model | showHiddenGrey = not model.showHiddenGrey }

        UserClickedReset ->
            -- the limit and the grey display are preferences, not filters:
            -- they survive a reset
            { model
                | hideTiny = GraphFilter.init.hideTiny
                , timeMode = GraphFilter.init.timeMode
                , period = GraphFilter.init.period
                , excludedAssets = GraphFilter.init.excludedAssets
            }


{-| Whole days from the day of `a` to the day of `b`, in either order.
-}
span : Time.Zone -> Time.Posix -> Time.Posix -> Period
span zone a b =
    let
        ( first, last ) =
            if Time.posixToMillis a <= Time.posixToMillis b then
                ( a, b )

            else
                ( b, a )
    in
    { from = (GraphFilter.dayBounds zone first).from
    , until = (GraphFilter.dayBounds zone last).until
    }


{-| The pointer is on `point` while the button is down: the range between
the edge the press started at and this one (design notes 2026-12-01: each
end snaps to the nearest slot edge while dragging). Back on the edge it
started from, the slot under the pointer. Not applied until release.
-}
dragTo : StripPoint -> GraphFilter.StripDrag -> GraphFilter.StripDrag
dragTo point drag =
    if not drag.endGrab && point == drag.anchor && drag.range == Nothing then
        drag

    else
        let
            a =
                Time.posixToMillis drag.anchor.edge

            b =
                Time.posixToMillis point.edge
        in
        { drag
            | range =
                Just
                    (if a == b then
                        point.slot

                     else
                        { from = Time.millisToPosix (min a b)
                        , until = Time.millisToPosix (max a b - 1)
                        }
                    )
        }


{-| The button comes up. A press that never moved is a click: it clears a
dragged period, else picks the nearest bar; a grabbed end line that never
moved changes nothing. A drag applies exactly the range it showed, unless it
holds no bar; then nothing changes.
-}
release : Time.Zone -> Model -> Model
release zone model =
    case model.stripDrag of
        Just drag ->
            let
                done =
                    { model | stripDrag = Nothing }
            in
            case drag.range of
                Nothing ->
                    if drag.endGrab then
                        done

                    else if GraphFilter.stripClickClears model then
                        { done | timeMode = AnyTime, period = Nothing }

                    else
                        click zone drag.anchor done

                Just range ->
                    if List.any (overlaps range) drag.bars then
                        { done | timeMode = DateRange, period = Just range }

                    else
                        done

        Nothing ->
            model


overlaps : Period -> Period -> Bool
overlaps a b =
    Time.posixToMillis a.from <= Time.posixToMillis b.until && Time.posixToMillis b.from <= Time.posixToMillis a.until


{-| A click on the strip picks the nearest bar: that day, or that week or
month when a bar spans several days. Never an empty slot.
-}
click : Time.Zone -> StripPoint -> Model -> Model
click zone point model =
    case point.nearest of
        Just bar ->
            { model
                | timeMode =
                    if GraphFilter.dayBounds zone bar.from == bar then
                        OneDay

                    else
                        DateRange
                , period = Just bar
            }

        Nothing ->
            model
