module Update.Pathfinder.GraphFilter exposing (update)

import Model.Pathfinder.GraphFilter as GraphFilter exposing (Model, Period, StripSlot, TimeMode(..))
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
            { model | excludedAssets = GraphFilter.init.excludedAssets }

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
                | excludedAssets =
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

        UserPressedStripBucket slot ->
            let
                pressed =
                    { model | stripHover = Nothing }
            in
            if GraphFilter.stripClickClears model then
                -- a click clears the dragged period, a drag picks a new one
                pressed |> dragFrom model slot True

            else
                -- picks the nearest bar at once, so a release anywhere keeps it
                pressed |> click zone slot |> dragFrom model slot False

        UserEnteredStripBucket slot ->
            case model.stripDrag of
                Just _ ->
                    dragTo zone slot model

                Nothing ->
                    { model | stripHover = slot.nearest }

        UserEnteredStripFold before after ->
            -- a fold has no transfers: the drag reaches the bar on the near
            -- side of it, seen from where it started
            case model.stripDrag of
                Just { anchor } ->
                    if Time.posixToMillis anchor.period.from <= Time.posixToMillis before.from then
                        dragTo zone (GraphFilter.barSlot before) model

                    else
                        dragTo zone (GraphFilter.barSlot after) model

                Nothing ->
                    { model | stripHover = Nothing }

        UserReleasedStripBucket slot ->
            dragTo zone slot model |> release

        UserLeftStrip end ->
            -- the drag goes on; past an end of the strip it reaches that end
            case end of
                Just slot ->
                    dragTo zone slot { model | stripHover = Nothing }

                Nothing ->
                    { model | stripHover = Nothing }

        UserReleasedOffStrip ->
            release model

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


{-| Starts a press on `anchor`; `before` is the model before the press, whose
time filter a drag over no bars goes back to.
-}
dragFrom : Model -> StripSlot -> Bool -> Model -> Model
dragFrom before anchor clears model =
    { model
        | stripDrag =
            Just
                { anchor = anchor
                , clears = clears
                , before = ( before.timeMode, before.period )
                }
    }


{-| The pointer is on `slot` while the button is down: from the first bar of
the dragged range to its last (a drag snaps to bars); a range without bars
goes back to the filter before the press. Back on the start slot, its
nearest bar alone. A press that would clear the period does nothing until it
moves.
-}
dragTo : Time.Zone -> StripSlot -> Model -> Model
dragTo zone slot model =
    case model.stripDrag of
        Just drag ->
            if drag.anchor.period /= slot.period then
                let
                    ( first, last ) =
                        if Time.posixToMillis drag.anchor.period.from <= Time.posixToMillis slot.period.from then
                            ( drag.anchor, slot )

                        else
                            ( slot, drag.anchor )

                    moved =
                        { drag | clears = False }
                in
                case ( first.atOrAfter, last.atOrBefore ) of
                    ( Just from, Just until ) ->
                        if Time.posixToMillis from.from <= Time.posixToMillis until.from then
                            { model | timeMode = DateRange, period = Just (union from until), stripDrag = Just moved }

                        else
                            restore moved model

                    _ ->
                        restore moved model

            else if drag.clears then
                model

            else
                click zone drag.anchor model |> (\m -> { m | stripDrag = Just drag })

        Nothing ->
            model


restore : { anchor : StripSlot, clears : Bool, before : ( TimeMode, Maybe Period ) } -> Model -> Model
restore drag model =
    { model
        | timeMode = Tuple.first drag.before
        , period = Tuple.second drag.before
        , stripDrag = Just drag
    }


{-| The button comes up: a press that never moved while a period was picked
clears it; anything else keeps what the drag picked.
-}
release : Model -> Model
release model =
    case model.stripDrag of
        Just { clears } ->
            if clears then
                { model | stripDrag = Nothing, timeMode = AnyTime, period = Nothing }

            else
                { model | stripDrag = Nothing }

        Nothing ->
            model


{-| A click on the strip picks the nearest bar: that day, or that week or
month when a bar spans several days. Never an empty slot.
-}
click : Time.Zone -> StripSlot -> Model -> Model
click zone slot model =
    case slot.nearest of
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


union : Period -> Period -> Period
union a b =
    { from = minPosix a.from b.from
    , until = maxPosix a.until b.until
    }


minPosix : Time.Posix -> Time.Posix -> Time.Posix
minPosix a b =
    if Time.posixToMillis a <= Time.posixToMillis b then
        a

    else
        b


maxPosix : Time.Posix -> Time.Posix -> Time.Posix
maxPosix a b =
    if Time.posixToMillis a >= Time.posixToMillis b then
        a

    else
        b
