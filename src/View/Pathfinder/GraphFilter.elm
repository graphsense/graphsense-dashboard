module View.Pathfinder.GraphFilter exposing (assetsSection, popover, statusRow, timeSection, toolbarButton)

{-| The on-graph filter UI: the toolbar button, its popover and the row of
active-filter chips above the graph.

Built from existing components (switch, buttons, icons) and the theme colours.
The chips, the count badge and the popover frame are drawn here until the
Figma components of the "Graph filters" frame are approved and generated;
then they move to the generated `Theme` modules.

-}

import Config.Pathfinder exposing (TracingMode(..))
import Config.View as View
import Css
import Css.Animations
import Css.Global
import Dict
import Hovercard
import Html.Styled as Html exposing (Html, div, input, span, text)
import Html.Styled.Attributes as HA exposing (css)
import Html.Styled.Events exposing (onInput, stopPropagationOn)
import Html.Styled.Keyed as Keyed
import Json.Decode
import Model.Pathfinder as Pathfinder
import Model.Pathfinder.GraphFilter as GraphFilter exposing (Bucket, Period, TimeMode(..))
import Model.Pathfinder.Tools exposing (ToolbarHovercardType(..), toolbarHovercardTypeToId)
import Msg.Pathfinder exposing (Msg(..))
import Msg.Pathfinder.GraphFilter as GraphFilterMsg
import RecordSetter as Rs
import Set
import Theme.Colors as Colors
import Theme.Html.Buttons as Buttons
import Theme.Html.GraphFilters as GraphFilters
import Theme.Html.SelectionControls exposing (SwitchSize(..))
import Time
import Util.Css
import Util.View exposing (hovercard, onClickWithStop, testId)
import View.Button as Button
import View.Controls as Controls
import View.Locale as Locale
import View.OptionChip as OptionChip


msg : GraphFilterMsg.Msg -> Msg
msg =
    GraphFilterMsg



-- TOOLBAR


{-| The filter icon for the toolbar, with the number of active filters.
Highlighted like the other toolbar tools while the popover is open.
-}
toolbarButton : View.Config -> { activeFilters : Int, open : Bool } -> Html Msg
toolbarButton vc { activeFilters, open } =
    GraphFilters.toolbarFilterButtonWithAttributes
        (GraphFilters.toolbarFilterButtonAttributes
            |> Rs.s_root
                [ HA.id (toolbarHovercardTypeToId Filter)
                , testId "gs-toolbar-filter"
                , HA.title (Locale.string vc.locale "Filters")
                , onClickWithStop (msg GraphFilterMsg.UserClickedToggleFilter)
                , css
                    [ Css.cursor Css.pointer
                    , Css.borderRadius (Css.px 5)
                    , Css.property "background-color"
                        (if open then
                            Colors.toolbarHighlight

                         else
                            "transparent"
                        )
                        |> Css.important
                    ]
                ]
            |> Rs.s_countBadge [ testId "gs-filter-count" ]
        )
        { countBadge = { count = String.fromInt activeFilters }
        , root = { badgeVisible = activeFilters > 0 }
        }



-- POPOVER


popover : View.Config -> Pathfinder.Model -> Hovercard.Model -> Html Msg
popover vc model hc =
    let
        f =
            model.graphFilter

        fiat =
            Locale.fiat vc.locale vc.preferredFiatCurrency

        none =
            { variant = text "" }

        below =
            GraphFilter.countBelowLimit vc.preferredFiatCurrency model.config.tracingMode f.limit model.network
    in
    -- the generated "Graph filter popover" (Graph filters frame): its card,
    -- header and footer; the sections are ours, in its slots
    GraphFilters.graphFilterPopoverWithInstances
        (GraphFilters.graphFilterPopoverAttributes
            |> Rs.s_root [ testId "gs-graph-filter" ]
            |> Rs.s_close
                [ css [ Css.cursor Css.pointer ]
                , HA.title (Locale.string vc.locale "Close")
                , onClickWithStop (msg GraphFilterMsg.UserClickedCloseFilter)
                ]
        )
        (GraphFilters.graphFilterPopoverInstances
            |> Rs.s_titleOfHeader
                (Just (div [ css GraphFilters.graphFilterPopoverTitleOfHeader_details.styles ] [ Locale.text vc.locale "Filters" ]))
            |> Rs.s_tinyTransfers
                (Just <|
                    div
                        [ css [ Css.width (Css.pct 100) ] ]
                        [ div [ css [ Css.displayFlex, Css.alignItems Css.flexStart, Css.property "gap" "10px" ] ]
                            [ div [ css [ Css.flexGrow (Css.num 1) ] ]
                                [ div [ css [ Css.fontWeight (Css.int 600) ] ] [ Locale.text vc.locale "Hide tiny transfers" ]
                                , div
                                    [ css
                                        [ Css.property "color" <|
                                            if f.hideTiny then
                                                Colors.blue500

                                            else
                                                Colors.greyBlue500
                                        , Css.marginTop (Css.px 2)
                                        ]
                                    ]
                                    [ text <|
                                        if f.hideTiny then
                                            Locale.interpolated vc.locale "{0} transfers under {1} hidden" [ String.fromInt below, fiat f.limit ]

                                        else
                                            Locale.interpolated vc.locale "Dust and gas top-ups, under {0}" [ fiat f.limit ]
                                    ]
                                ]
                            , span [ testId "gs-filter-tiny" ]
                                [ Controls.toggle
                                    { size = SwitchSizeBig
                                    , selected = f.hideTiny
                                    , disabled = False
                                    , msg = msg GraphFilterMsg.UserToggledHideTiny
                                    }
                                ]
                            ]
                        , if f.editingLimit then
                            limitEditor vc model

                          else
                            div [ css [ Css.displayFlex, Css.marginTop (Css.px 4) ] ]
                                [ link vc (Locale.string vc.locale "Change limit") (msg GraphFilterMsg.UserClickedChangeLimit) ]
                        ]
                )
            |> Rs.s_time (Just (timeSection vc model))
            |> Rs.s_assets (Just (assetsSection vc model))
            |> Rs.s_greyLabel
                (Just (div [ css GraphFilters.graphFilterPopoverGreyLabel_details.styles ] [ Locale.text vc.locale "Grey out instead of hiding" ]))
        )
        { anyTime = none
        , oneDay = none
        , dateRange = none
        , eth = none
        , usdt = none
        , usdc = none
        , tinySwitch = none
        , changeLimit = none
        , greySwitch =
            { variant =
                span [ testId "gs-filter-grey" ]
                    [ Controls.toggle
                        { size = SwitchSizeBig
                        , selected = f.showHiddenGrey
                        , disabled = False
                        , msg = msg GraphFilterMsg.UserToggledShowHidden
                        }
                    ]
            }
        , reset = { variant = link vc (Locale.string vc.locale "Reset") (msg GraphFilterMsg.UserClickedReset) }
        }
        |> Html.toUnstyled
        |> List.singleton
        |> hovercard vc hc (Util.Css.zIndexMainValue + 1)


limitEditor : View.Config -> Pathfinder.Model -> Html Msg
limitEditor vc model =
    GraphFilters.limitEditorWithInstances
        (GraphFilters.limitEditorAttributes
            |> Rs.s_root
                [ css
                    -- as wide as the popover, which is narrower than the frame
                    [ Css.marginTop (Css.px 8)
                    , Css.width (Css.pct 100) |> Css.important
                    , Css.boxSizing Css.borderBox |> Css.important
                    ]
                ]
        )
        (GraphFilters.limitEditorInstances |> Rs.s_limitInput (Just (limitInput model)))
        { root =
            { label = Locale.string vc.locale "Hide transfers under"
            , currency = String.toUpper vc.preferredFiatCurrency
            }
        , done = { variant = link vc (Locale.string vc.locale "Done") (msg GraphFilterMsg.UserClickedLimitDone) }
        }


{-| The field of the limit editor: a number input in place of the drawn one.
The arrows move the limit by 10; any value can still be typed.
-}
limitInput : Pathfinder.Model -> Html Msg
limitInput model =
    input
        [ HA.type_ "number"
        , HA.min "0"
        , HA.step "10"
        , testId "gs-filter-limit"
        , HA.value (String.fromFloat model.graphFilter.limit)
        , onInput
            (String.toFloat
                >> Maybe.withDefault model.graphFilter.limit
                >> GraphFilterMsg.UserChangedLimit
                >> msg
            )
        , css
            [ Css.width (Css.px 140)
            , Css.height (Css.px 32)
            , Css.padding2 Css.zero (Css.px 8)
            , Css.fontSize (Css.px 13)
            , Css.borderRadius (Css.px 4)
            , Css.border3 (Css.px 1) Css.solid Css.transparent
            , Css.property "border-color" Colors.greyBlue200
            , Css.boxSizing Css.borderBox
            ]
        ]
        []


{-| The header of a popover section: its title, and the current value on the
right if there is one. `title` comes translated, so check-lang sees the
literal key at the call.
-}
sectionHeader : String -> Maybe String -> Html Msg
sectionHeader title value =
    GraphFilters.filterSectionHeaderWithAttributes
        (GraphFilters.filterSectionHeaderAttributes
            |> Rs.s_root [ css [ Css.width (Css.pct 100) |> Css.important, Css.marginBottom (Css.px 8) ] ]
        )
        { root =
            { title = title
            , value = Maybe.withDefault "" value
            , valueVisible = value /= Nothing
            }
        }


optionChip : String -> Bool -> Msg -> Html Msg
optionChip =
    OptionChip.view "gs-filter-asset"


{-| `label` comes translated, so check-lang sees the literal key at the call.
-}
link : View.Config -> String -> Msg -> Html Msg
link vc label onClick =
    Button.defaultConfig
        |> Rs.s_text label
        |> Rs.s_onClick (Just onClick)
        |> Rs.s_onClickWithStop True
        |> Rs.s_size Buttons.ButtonSizeSmall
        |> Button.linkButtonBlue vc



-- STATUS ROW


{-| The one status row under the toolbar, so nobody forgets the graph is
narrowed: focus (`focusItems`, first) and the filters that are on, with one
"Clear all" for both. Nothing while neither is on.
-}
statusRow : View.Config -> List (Html Msg) -> Pathfinder.Model -> Html Msg
statusRow vc focusItems model =
    let
        filtersOn =
            GraphFilter.isActive f

        f =
            model.graphFilter

        r =
            model.highlighting.filter

        hidden =
            Set.size r.hiddenTxs + Set.size r.hiddenAggEdges

        included =
            GraphFilter.assetsOnGraph model.config.tracingMode model.network
                |> List.filter (\a -> not (Set.member a f.excludedAssets))
                |> List.map String.toUpper

        -- one chip per filter that is on, in the slots of the generated
        -- "Filter status row"; a slot of a filter that is off stays empty
        chip =
            Maybe.map (filterChip vc) >> Maybe.withDefault (Html.text "") >> Just

        tinyChip =
            if f.hideTiny then
                Just
                    ( Locale.string vc.locale "Hiding"
                    , Locale.interpolated vc.locale "tiny transfers (< {0})" [ Locale.fiat vc.locale vc.preferredFiatCurrency f.limit ]
                    , GraphFilterMsg.UserToggledHideTiny
                    )

            else
                Nothing

        timeChip =
            f.period
                |> Maybe.map
                    (\{ from, until } ->
                        ( Locale.string vc.locale "Time"
                        , periodLabel vc f.timeMode { from = from, until = until }
                        , GraphFilterMsg.UserChangedPeriod Nothing
                        )
                    )

        assetsChip =
            if Set.isEmpty f.excludedAssets then
                Nothing

            else
                Just
                    ( Locale.string vc.locale "Assets"
                    , if List.isEmpty included then
                        Locale.string vc.locale "none"

                      else
                        String.join ", " included
                    , GraphFilterMsg.UserClickedClearAssets
                    )

        noText =
            { label = "", value = "" }
    in
    if not filtersOn && List.isEmpty focusItems then
        Html.text ""

    else
        GraphFilters.filterStatusRowWithInstances
            (GraphFilters.filterStatusRowAttributes
                |> Rs.s_root
                    [ testId "gs-filter-status"
                    , css
                        [ Css.flexWrap Css.wrap
                        , Css.property "pointer-events" "all"
                        , Css.fontSize (Css.px 12)
                        ]
                    ]
            )
            (GraphFilters.filterStatusRowInstances
                |> Rs.s_summaryOfFilterStatusRow
                    -- the slot takes focus first, then the filter summary;
                    -- `display: contents` lets them join the row's own gaps
                    (Just
                        (div [ css [ Css.property "display" "contents" ] ]
                            (focusItems
                                ++ [ if filtersOn then
                                        summaryChip vc f.showHiddenGrey hidden

                                     else
                                        Html.text ""
                                   ]
                            )
                        )
                    )
                |> Rs.s_tinyChip (chip tinyChip)
                |> Rs.s_timeChip (chip timeChip)
                |> Rs.s_assetsChip (chip assetsChip)
            )
            { summaryOfFilterStatusRow = { summary = "" }
            , tinyChip = noText
            , timeChip = noText
            , assetsChip = noText
            , clearAll = { variant = link vc (Locale.string vc.locale "Clear all") UserClickedClearAll }
            }


summaryChip : View.Config -> Bool -> Int -> Html Msg
summaryChip vc grey hidden =
    GraphFilters.filterSummaryChipWithAttributes
        (GraphFilters.filterSummaryChipAttributes |> Rs.s_root [ testId "gs-filter-summary" ])
        { root =
            { summary =
                case ( grey, hidden ) of
                    ( True, 1 ) ->
                        Locale.string vc.locale "Filters on · 1 edge greyed out"

                    ( True, _ ) ->
                        Locale.interpolated vc.locale "Filters on · {0} edges greyed out" [ String.fromInt hidden ]

                    ( False, 1 ) ->
                        Locale.string vc.locale "Filters on · 1 edge hidden"

                    ( False, _ ) ->
                        Locale.interpolated vc.locale "Filters on · {0} edges hidden" [ String.fromInt hidden ]
            }
        }


filterChip : View.Config -> ( String, String, GraphFilterMsg.Msg ) -> Html Msg
filterChip vc ( label, value, clear ) =
    GraphFilters.filterChipWithAttributes
        (GraphFilters.filterChipAttributes
            |> Rs.s_root [ testId "gs-filter-chip" ]
            |> Rs.s_remove
                [ css [ Css.cursor Css.pointer ]
                , HA.title (Locale.string vc.locale "Remove this filter")
                , testId "gs-filter-chip-remove"
                , onClickWithStop (msg clear)
                ]
        )
        { root = { label = label ++ ":", value = value } }



-- TIME


{-| The most bars the activity strip draws; longer spans get several days per
bar.
-}
maxBars : Int
maxBars =
    120


{-| The assets on the graph, to show or hide: none yet, one (nothing to
choose: a sentence, Adva 2026-12-01), or a chip per asset. Exposed only so
scenario tests can render it: the popover is a hovercard.
-}
assetsSection : View.Config -> Pathfinder.Model -> Html Msg
assetsSection vc model =
    let
        f =
            model.graphFilter

        assets =
            GraphFilter.assetsOnGraph model.config.tracingMode model.network
    in
    div []
        [ sectionHeader (Locale.string vc.locale "Assets") Nothing
        , if List.isEmpty assets then
            div [ css [ Css.property "color" Colors.greyBlue500 ] ] [ Locale.text vc.locale "No transfers on the graph yet" ]

          else if List.length assets == 1 && Set.isEmpty f.excludedAssets then
            -- nothing to choose from (Adva, 2026-12-01); a lone asset
            -- that is hidden keeps its chip, so it can be shown again
            GraphFilters.assetsOnlyNoteWithAttributes
                { root = [ testId "gs-filter-assets-only" ], sentence = [] }
                { root = { sentence = Locale.interpolated vc.locale "Only {0} on the graph" (List.map String.toUpper assets) } }

          else
            let
                shown =
                    List.filter (\a -> not (Set.member a f.excludedAssets)) assets

                -- the last shown chip stays on: a click shakes it and shows
                -- a hint instead (Adva, round 02); keyed by the click count,
                -- so each click shakes it again
                chip asset =
                    if shown == [ asset ] then
                        ( asset ++ "-" ++ String.fromInt f.lastAssetNudge
                        , span
                            [ css
                                (if f.lastAssetNudge > 0 then
                                    [ Css.display Css.inlineBlock, Css.animationName shake, Css.animationDuration (Css.ms 300) ]

                                 else
                                    [ Css.display Css.inlineBlock ]
                                )
                            ]
                            [ optionChip (String.toUpper asset) True (msg GraphFilterMsg.UserClickedLastAsset) ]
                        )

                    else
                        ( asset
                        , optionChip (String.toUpper asset)
                            (not (Set.member asset f.excludedAssets))
                            (msg (GraphFilterMsg.UserToggledAsset asset))
                        )
            in
            div []
                [ Keyed.node "div"
                    [ css [ Css.displayFlex, Css.flexWrap Css.wrap, Css.alignItems Css.center, Css.property "gap" "4px" ] ]
                    (List.map chip assets)
                , if f.lastAssetNudge > 0 then
                    div [ testId "gs-filter-assets-last", css [ Css.property "color" Colors.greyBlue500, Css.fontSize (Css.px 11), Css.marginTop (Css.px 6) ] ]
                        [ Locale.text vc.locale "At least one asset stays shown" ]

                  else
                    text ""
                , if Dict.isEmpty model.network.conversions then
                    text ""

                  else
                    div [ css [ Css.property "color" Colors.greyBlue500, Css.fontSize (Css.px 11), Css.marginTop (Css.px 6) ] ]
                        [ Locale.text vc.locale "A swap stays on the graph as long as one of its two assets is shown." ]
                ]
        ]


{-| A small sideways shake, for a click that changes nothing.
-}
shake : Css.Animations.Keyframes {}
shake =
    Css.Animations.keyframes
        [ ( 0, [ Css.Animations.transform [ Css.translateX Css.zero ] ] )
        , ( 25, [ Css.Animations.transform [ Css.translateX (Css.px -3) ] ] )
        , ( 50, [ Css.Animations.transform [ Css.translateX (Css.px 3) ] ] )
        , ( 75, [ Css.Animations.transform [ Css.translateX (Css.px -2) ] ] )
        , ( 100, [ Css.Animations.transform [ Css.translateX Css.zero ] ] )
        ]


timeSection : View.Config -> Pathfinder.Model -> Html Msg
timeSection vc model =
    let
        f =
            model.graphFilter

        zone =
            vc.locale.zone

        activityWith unfold =
            GraphFilter.activity vc.preferredFiatCurrency zone maxBars unfold model.config.tracingMode f model.network

        foldCount =
            List.filterMap .gapBefore >> List.length

        daily =
            List.all (\b -> Time.posixToMillis b.period.until - Time.posixToMillis b.period.from < dayMillis)

        -- bars at the 12 px cap leave width unused: open the shortest fold
        -- again, as long as the strip still fits in day bars (design notes
        -- of 2026-12-01); what width is left goes to the folds
        unfolded unfold bs =
            let
                next =
                    activityWith (unfold + 1)
            in
            if (stripLayout bs).capped && foldCount next < foldCount bs && daily next && (stripLayout next).fits then
                unfolded (unfold + 1) next

            else
                bs

        buckets =
            unfolded 0 (activityWith 0)

        modeChip label mode =
            optionChip label (f.timeMode == mode) (msg (GraphFilterMsg.UserChoseTimeMode mode))

        dateValue =
            Maybe.map (GraphFilter.toDateString zone) >> Maybe.withDefault ""

        bounds =
            case ( List.head buckets, List.reverse buckets |> List.head ) of
                ( Just first, Just last ) ->
                    [ HA.min (GraphFilter.toDateString zone first.period.from)
                    , HA.max (GraphFilter.toDateString zone last.period.until)
                    ]

                _ ->
                    []
    in
    div [ testId "gs-filter-time" ]
        [ sectionHeader (Locale.string vc.locale "Time") (Maybe.map (periodLabel vc f.timeMode) f.period)
        , case model.config.tracingMode of
            AggregateTracingMode ->
                div [ css [ Css.property "color" Colors.greyBlue500 ] ]
                    [ Locale.text vc.locale "The time filter works in the transaction view" ]

            TransactionTracingMode ->
                div [ css [ Css.displayFlex, Css.flexDirection Css.column, Css.property "gap" "8px" ] ]
                    [ GraphFilters.timeModes
                        { anyTime = { variant = modeChip (Locale.string vc.locale "Any time") AnyTime }
                        , oneDay = { variant = modeChip (Locale.string vc.locale "One day") OneDay }
                        , dateRange = { variant = modeChip (Locale.string vc.locale "Date range") DateRange }
                        }

                    -- above the date fields: they appear when a drag starts,
                    -- and must not push the strip away from the pointer
                    , activityStrip vc f buckets
                    , case f.timeMode of
                        AnyTime ->
                            text ""

                        OneDay ->
                            dateField vc "gs-filter-day" bounds (dateValue (Maybe.map .from f.period)) GraphFilterMsg.UserChangedDay

                        DateRange ->
                            div [ css [ Css.displayFlex, Css.alignItems Css.center, Css.property "gap" "8px" ] ]
                                [ dateField vc "gs-filter-from" bounds (dateValue (Maybe.map .from f.period)) GraphFilterMsg.UserChangedFrom
                                , span [ css [ Css.property "color" Colors.greyBlue500 ] ] [ Locale.text vc.locale "to" ]
                                , dateField vc "gs-filter-until" bounds (dateValue (Maybe.map .until f.period)) GraphFilterMsg.UserChangedUntil
                                ]
                    ]
        ]


periodLabel : View.Config -> TimeMode -> Period -> String
periodLabel vc mode { from, until } =
    if mode == OneDay then
        Locale.timestampDateUniform vc.locale from

    else
        Locale.timestampDateUniform vc.locale from ++ " – " ++ Locale.timestampDateUniform vc.locale until


{-| A native date input. The browser draws its picker; `color-scheme` makes it
follow the app's light or dark mode rather than the system's.
-}
dateField : View.Config -> String -> List (Html.Attribute Msg) -> String -> (String -> GraphFilterMsg.Msg) -> Html Msg
dateField vc tid bounds value toMsg =
    input
        ([ HA.type_ "date"
         , testId tid
         , HA.value value
         , onInput (toMsg >> msg)
         , css
            [ Css.flexGrow (Css.num 1)
            , Css.minWidth Css.zero
            , Css.height (Css.px 30)
            , Css.padding2 Css.zero (Css.px 8)
            , Css.borderRadius (Css.px 4)
            , Css.border3 (Css.px 1) Css.solid Css.transparent
            , Css.property "border-color" Colors.greyBlue200
            , Css.property "color" Colors.greyBlue900
            , Css.property "background-color" Colors.white
            , Css.property "color-scheme"
                (if vc.lightmode then
                    "light"

                 else
                    "dark"
                )

            -- the picker's background is the browser's; only its accent
            -- (chosen day, highlights) can take the app's blue
            , Css.property "accent-color" Colors.blue500
            , Css.boxSizing Css.borderBox
            , Css.fontSize (Css.px 12)
            ]
         ]
            ++ bounds
        )
        []


{-| The width of the strip's drawing area: the popover (320) less its padding
(2 × 12) and the strip's own (2 × 4).
-}
stripWidth : Float
stripWidth =
    316


{-| The width of a folded quiet stretch (see `GraphFilter.activity`), as in
the design prototype (v3): a hatched band that grows with the stretch (log
scale, 12 to 40 px), plus its margins.
-}
foldWidth : Int -> Float
foldWidth days =
    4 + 10 * logBase 10 (toFloat (max 1 days)) |> round |> toFloat |> clamp 12 40 |> (+) 3


{-| The widest a bar gets in a stretched slot (see `stripLayout`).
-}
maxBarWidth : Float
maxBarWidth =
    12


{-| Where a bar of `width` sits in its slot: a slot wider than the bar moves
it towards the strip's end it is closer to, so the first bar starts at the
left end and the last one ends at the right.
-}
barInset : Placed -> Float -> Float -> Float
barInset p room width =
    let
        along =
            if stripWidth - p.w <= 0 then
                0.5

            else
                clamp 0 1 (p.x / (stripWidth - p.w))
    in
    (room - width) * along


dayMillis : Int
dayMillis =
    86400000


{-| What the strip draws, left to right, with its position in the drawing
area. A fold carries the buckets right before and after it.
-}
type StripItem
    = FoldItem Int Bucket Bucket
    | BarItem Bucket


type alias Placed =
    { x : Float, w : Float, item : StripItem }


{-| Where everything goes on the strip (design notes of 2026-11-30): every
bar gets a slot of the same width, the drawing width shared out, but between
2 and 12 px. Bars at the 12 px cap leave width over: the folds share it. A
case without folds stretches its slots over the whole width instead, so the
first and last bar sit at the strip's ends, under their dates (Adva,
2026-12-15); its bars stay at most `maxBarWidth` wide. When the slots would
not fit at 2 px, the folds shrink to their minimum first.
-}
stripLayout : List Bucket -> { items : List Placed, runs : List ( Float, Float ), slot : Float, capped : Bool, fits : Bool }
stripLayout buckets =
    let
        slots =
            List.length buckets |> max 1 |> toFloat

        folds =
            List.filterMap .gapBefore buckets

        fit fw =
            ( fw, (stripWidth - List.sum (List.map fw folds)) / slots )

        ( fullFolds, fullSlot ) =
            fit foldWidth

        -- the bars would be wider than 12 px: they stay at 12, and the
        -- folds share the rest of the width, keeping their size order
        capped =
            fullSlot > 12

        spread =
            if capped && not (List.isEmpty folds) then
                (stripWidth - 12 * slots) / List.sum (List.map fullFolds folds)

            else
                1

        ( foldW, slot ) =
            if capped && not (List.isEmpty folds) then
                ( fullFolds >> (*) spread, 12 )

            else if capped then
                ( fullFolds, fullSlot )

            else if fullSlot >= 2 then
                ( fullFolds, fullSlot )

            else
                fit (always (foldWidth 1))
                    |> Tuple.mapSecond (max 2)

        total =
            slot * slots + List.sum (List.map foldW folds)

        offset =
            max 0 ((stripWidth - total) / 2)

        place b ( x, acc, runs ) =
            let
                ( x1, withFold, runs1 ) =
                    case ( b.gapBefore, acc ) of
                        ( Just days, { item } :: _ ) ->
                            let
                                before =
                                    case item of
                                        BarItem p ->
                                            p

                                        FoldItem _ _ p ->
                                            p
                            in
                            ( x + foldW days
                            , { x = x, w = foldW days, item = FoldItem days before b } :: acc
                            , ( x + foldW days, x + foldW days ) :: runs
                            )

                        _ ->
                            ( x, acc, runs )
            in
            ( x1 + slot
            , { x = x1, w = slot, item = BarItem b } :: withFold
            , case runs1 of
                ( from, _ ) :: rest ->
                    ( from, x1 + slot ) :: rest

                [] ->
                    [ ( x1, x1 + slot ) ]
            )

        ( _, placed, runEdges ) =
            List.foldl place ( offset, [], [] ) buckets
    in
    { items = List.reverse placed
    , runs = List.reverse runEdges
    , slot = slot
    , capped = capped
    , fits = fullSlot >= 2
    }


{-| Transfers per bar, height relative to the busiest bar (square root, at
least 3 px, so small days stay visible next to a big one). Press a bar to pick
it, drag to pick a period. Bars outside the picked period are light. Hovering
a bar or a fold shows its details at once (not while dragging).
-}
activityStrip : View.Config -> GraphFilter.Model -> List Bucket -> Html Msg
activityStrip vc f buckets =
    let
        dragging =
            f.stripDrag /= Nothing

        -- while dragging, the range the drag would apply (design notes
        -- 2026-12-01: shown while dragging, applied on release)
        period =
            case f.stripDrag |> Maybe.andThen .range of
                Just range ->
                    Just range

                Nothing ->
                    f.period

        -- the bar a click would pick: outlined, with its tooltip (also over
        -- an empty slot next to it)
        target =
            if dragging then
                Nothing

            else
                f.stripHover

        clears =
            GraphFilter.stripClickClears f

        -- over a fold only the fold's tooltip shows, not the bar a click
        -- would pick (Adva, round 02: one tooltip, for what is under the
        -- pointer)
        overFold =
            case f.stripHoverSlot of
                Just slot ->
                    layout.items
                        |> List.any
                            (\p ->
                                case p.item of
                                    FoldItem _ _ _ ->
                                        startOf p == Time.posixToMillis slot.from

                                    BarItem _ ->
                                        False
                            )

                Nothing ->
                    False

        top =
            buckets |> List.map .count |> List.maximum |> Maybe.withDefault 0

        inPeriod b =
            case period of
                Just p ->
                    Time.posixToMillis b.period.from <= Time.posixToMillis p.until && Time.posixToMillis b.period.until >= Time.posixToMillis p.from

                Nothing ->
                    True

        -- the left and right half of a slot or fold, each with the edge on
        -- its side: where a drag from or to there snaps
        halves p w left right =
            [ ( 0, left ), ( w / 2, right ) ]
                |> List.map
                    (\( x, point ) ->
                        div
                            [ css
                                [ Css.position Css.absolute
                                , Css.top Css.zero
                                , Css.bottom Css.zero
                                , Css.left (Css.px x)
                                , Css.width (Css.px (w / 2))
                                ]
                            , stopPropagationOn "mousedown"
                                (pressGeometry (p.x + x)
                                    |> Json.Decode.map (\g -> ( msg (GraphFilterMsg.UserPressedStrip barPeriods g point), True ))
                                )
                            , stopPropagationOn "mouseenter" (Json.Decode.succeed ( msg (GraphFilterMsg.UserEnteredStrip point), True ))
                            ]
                            []
                    )

        -- what each half slot or fold points at, by x in the drawing area,
        -- for a drag that follows the pointer off the strip
        zones =
            layout.items
                |> List.concatMap
                    (\p ->
                        [ ( p.x, p.x + p.w / 2, pointAt p (startOf p) )
                        , ( p.x + p.w / 2, p.x + p.w, pointAt p (endOf p) )
                        ]
                    )

        -- behind the bars, over the whole strip and its padding: a press
        -- beside the bars (a short case leaves room left and right of
        -- them) starts at the strip's nearer end, like a drag past an end
        catcher =
            div
                [ testId "gs-filter-strip-catcher"
                , css
                    [ Css.position Css.absolute
                    , Css.top Css.zero
                    , Css.bottom Css.zero
                    , Css.left (Css.px -4)
                    , Css.right (Css.px -4)
                    ]
                , stopPropagationOn "mousedown"
                    (pressGeometry -4
                        |> Json.Decode.andThen
                            (\g ->
                                Json.Decode.field "clientX" Json.Decode.float
                                    |> Json.Decode.andThen
                                        (\x ->
                                            case GraphFilter.stripPointAt g x of
                                                Just point ->
                                                    Json.Decode.succeed ( msg (GraphFilterMsg.UserPressedStrip barPeriods g point), True )

                                                Nothing ->
                                                    Json.Decode.fail "no strip"
                                        )
                            )
                    )
                ]
                []

        -- at a press on an element at `x` in the drawing area: where the
        -- drawing area is on the page (pointer page x minus its x in the
        -- element minus the element's x)
        pressGeometry x =
            Json.Decode.map2 (\client offset -> { left = client - offset - x, zones = zones })
                (Json.Decode.field "clientX" Json.Decode.float)
                (Json.Decode.field "offsetX" Json.Decode.float)

        layout =
            stripLayout buckets

        -- the 1 px space between bars, dropped when they get narrow
        space =
            if layout.slot < 4 then
                0

            else
                1

        -- long cases are dated by month, as the day would not fit
        long =
            case ( List.head buckets, List.reverse buckets |> List.head ) of
                ( Just fst, Just l ) ->
                    Time.posixToMillis l.period.until - Time.posixToMillis fst.period.from > 300 * dayMillis

                _ ->
                    False

        date format =
            Locale.timestampWithFormat format vc.locale

        tip shown p lines =
            if dragging then
                text ""

            else
                tooltip shown (p.x + p.w / 2) lines

        place p attrs =
            div
                (css
                    [ Css.position Css.absolute
                    , Css.top Css.zero
                    , Css.bottom Css.zero
                    , Css.left (Css.px p.x)
                    , Css.width (Css.px p.w)
                    ]
                    :: attrs
                )

        -- the bars, by their centre: what a slot's click and drag snap to
        bars =
            layout.items
                |> List.filterMap
                    (\p ->
                        case p.item of
                            BarItem b ->
                                if b.count > 0 then
                                    Just ( p.x + p.w / 2, b.period )

                                else
                                    Nothing

                            FoldItem _ _ _ ->
                                Nothing
                    )

        barPeriods =
            List.map Tuple.second bars

        nearestTo p =
            bars
                |> List.sortBy (\( c, _ ) -> abs (c - (p.x + p.w / 2)))
                |> List.head
                |> Maybe.map Tuple.second

        -- where a slot or fold starts and ends: the end of one is the start
        -- of the next, in milliseconds
        startOf p =
            case p.item of
                BarItem b ->
                    Time.posixToMillis b.period.from

                FoldItem _ before _ ->
                    Time.posixToMillis before.period.until + 1

        endOf p =
            case p.item of
                BarItem b ->
                    Time.posixToMillis b.period.until + 1

                FoldItem _ _ after ->
                    Time.posixToMillis after.period.from

        pointAt p edge =
            { nearest = nearestTo p
            , edge = Time.millisToPosix edge
            , slot = { from = Time.millisToPosix (startOf p), until = Time.millisToPosix (endOf p - 1) }
            }

        -- the x of a moment on the strip: within a slot in proportion, in a
        -- fold on its nearer side, before or after the strip at its ends
        xOf t =
            let
                go items =
                    case items of
                        p :: rest ->
                            if t <= endOf p || List.isEmpty rest then
                                case p.item of
                                    FoldItem _ _ _ ->
                                        if t - startOf p < endOf p - t then
                                            p.x

                                        else
                                            p.x + p.w

                                    BarItem _ ->
                                        p.x + p.w * (toFloat (t - startOf p) / toFloat (max 1 (endOf p - startOf p)) |> clamp 0 1)

                            else
                                go rest

                        [] ->
                            0
            in
            go layout.items

        -- the picked range: a light fill behind the bars and a blue line at
        -- each end (design notes 2026-12-01)
        ( rangeFill, rangeEdges ) =
            case period of
                Just r ->
                    let
                        x0 =
                            xOf (Time.posixToMillis r.from)

                        x1 =
                            xOf (Time.posixToMillis r.until + 1)

                        box attrs x w =
                            div
                                [ css
                                    ([ Css.position Css.absolute
                                     , Css.top Css.zero
                                     , Css.bottom Css.zero
                                     , Css.left (Css.px x)
                                     , Css.width (Css.px w)
                                     , Css.property "pointer-events" "none"
                                     ]
                                        ++ attrs
                                    )
                                ]
                                []

                        edge x =
                            box [ Css.property "background-color" Colors.blue500 ] (x - 1) 2

                        -- an end line can be grabbed and dragged (Matthias,
                        -- 2026-12-11): a 10 px handle over it; the other end
                        -- stays. Not while dragging, so the halves below get
                        -- the pointer.
                        handle tid x otherEnd =
                            if dragging then
                                text ""

                            else
                                div
                                    [ testId tid
                                    , css
                                        [ Css.position Css.absolute
                                        , Css.top Css.zero
                                        , Css.bottom Css.zero
                                        , Css.left (Css.px (x - 5))
                                        , Css.width (Css.px 10)
                                        , Css.property "cursor" "col-resize"
                                        ]
                                    , HA.title (Locale.string vc.locale "Drag to move this end")
                                    , stopPropagationOn "mousedown"
                                        (pressGeometry (x - 5)
                                            |> Json.Decode.map
                                                (\g ->
                                                    ( msg
                                                        (GraphFilterMsg.UserGrabbedStripEdge barPeriods
                                                            g
                                                            { nearest = Nothing, edge = Time.millisToPosix otherEnd, slot = r }
                                                        )
                                                    , True
                                                    )
                                                )
                                        )
                                    ]
                                    []
                    in
                    ( [ box [ Css.property "background-color" Colors.blue50 ] x0 (max 2 (x1 - x0)) ]
                    , [ div [ testId "gs-filter-strip-range" ]
                            [ edge x0
                            , edge x1
                            , handle "gs-filter-strip-start" x0 (Time.posixToMillis r.until + 1)
                            , handle "gs-filter-strip-end" x1 (Time.posixToMillis r.from)
                            ]
                      ]
                    )

                Nothing ->
                    ( [], [] )

        view p =
            case p.item of
                FoldItem days _ _ ->
                    place p
                        [ testId "gs-filter-strip-gap"
                        , css [ Css.hover [ Css.Global.descendants [ Css.Global.class tipClass [ Css.displayFlex ] ] ] ]
                        ]
                        ([ div
                            [ css
                                [ Css.position Css.absolute
                                , Css.top (Css.px 1)
                                , Css.bottom (Css.px 1)
                                , Css.left (Css.px 1.5)
                                , Css.right (Css.px 1.5)
                                , Css.borderRadius (Css.px 2)
                                , Css.property "background"
                                    ("repeating-linear-gradient(45deg, "
                                        ++ Colors.greyBlue200
                                        ++ " 0 1.5px, "
                                        ++ Colors.greyBlue50
                                        ++ " 1.5px 3.5px)"
                                    )
                                ]
                            ]
                            []
                         , tip False p [ gapLength vc days ]
                         ]
                            ++ halves p p.w (pointAt p (startOf p)) (pointAt p (endOf p))
                        )

                BarItem b ->
                    let
                        barW =
                            min maxBarWidth (p.w - space)

                        inset =
                            barInset p (p.w - space) barW
                    in
                    place p
                        [ testId "gs-filter-strip-bar" ]
                        ([ -- behind the bar: the bar a click would pick
                           if target == Just b.period && not clears then
                            div
                                [ testId "gs-filter-strip-target"
                                , css
                                    [ Css.position Css.absolute
                                    , Css.top (Css.px 0.75)
                                    , Css.bottom (Css.px 0.75)
                                    , Css.left (Css.px (inset - 1.5))
                                    , Css.width (Css.px (max 4 (barW + 3)))
                                    , Css.boxSizing Css.borderBox
                                    , Css.borderRadius (Css.px 2)
                                    , Css.border3 (Css.px 1.5) Css.solid Css.transparent
                                    , Css.property "border-color" Colors.blue400
                                    , Css.property "background-color" Colors.blue50
                                    , Css.property "pointer-events" "none"
                                    ]
                                ]
                                []

                           else
                            text ""
                         , if b.count > 0 && top > 0 then
                            div
                                [ testId "gs-filter-strip-fill"
                                , HA.style "left" (String.fromFloat inset ++ "px")
                                , HA.style "width" (String.fromFloat barW ++ "px")
                                , css
                                    [ Css.position Css.absolute
                                    , Css.bottom (Css.px 3)
                                    , Css.height (Css.px (3 + sqrt (toFloat b.count / toFloat top) * 22))
                                    , Css.borderRadius (Css.px 1)
                                    , Css.property "background-color" <|
                                        if inPeriod b then
                                            Colors.greyBlue500

                                        else
                                            Colors.greyBlue100
                                    ]
                                ]
                                []

                           else
                            text ""
                         , tip (target == Just b.period && b.count > 0 && not overFold)
                            p
                            [ if Time.posixToMillis b.period.until - Time.posixToMillis b.period.from < dayMillis then
                                date "d MMM yyyy" b.period.from

                              else
                                date "d MMM" b.period.from ++ " – " ++ date "d MMM yyyy" b.period.until
                            , case b.count of
                                0 ->
                                    Locale.string vc.locale "No transfers"

                                1 ->
                                    Locale.string vc.locale "1 transfer"

                                n ->
                                    Locale.interpolated vc.locale "{0} transfers" [ String.fromInt n ]
                            ]
                         ]
                            ++ halves p p.w (pointAt p (startOf p)) (pointAt p (endOf p))
                        )

        -- from the first slot to the end of the last, folds included
        extent =
            case ( List.head layout.items, List.reverse layout.items |> List.head ) of
                ( Just l, Just r ) ->
                    Just ( l.x, r.x + r.w )

                _ ->
                    Nothing

        -- a thin line under the whole strip, through the folds too, so an
        -- empty day reads as no bar rather than as a hole
        baseline =
            Maybe.map baselineAt >> Maybe.map List.singleton >> Maybe.withDefault []

        baselineAt ( from, until ) =
            div
                [ css
                    [ Css.position Css.absolute
                    , Css.left (Css.px from)
                    , Css.width (Css.px (until - from))
                    , Css.bottom (Css.px 3)
                    , Css.height (Css.px 1)
                    , Css.property "background-color" Colors.greyBlue100
                    ]
                ]
                []

        -- one date per fold, on its right: the first day with activity
        -- after it; dropped where it would overlap the one before or run
        -- past the edge
        gapDates =
            layout.items
                |> List.foldl
                    (\p ( lastEnd, acc ) ->
                        case p.item of
                            FoldItem _ _ after ->
                                let
                                    label =
                                        date
                                            (if long then
                                                "MMM yyyy"

                                             else
                                                "d MMM"
                                            )
                                            after.period.from

                                    x =
                                        p.x + p.w

                                    end =
                                        x + labelWidth label
                                in
                                if x < lastEnd + 4 || end > stripWidth then
                                    ( lastEnd, acc )

                                else
                                    ( end
                                    , span [ css [ Css.position Css.absolute, Css.left (Css.px x), Css.whiteSpace Css.noWrap ] ] [ text label ] :: acc
                                    )

                            BarItem _ ->
                                ( lastEnd, acc )
                    )
                    ( -1000, [] )
                |> Tuple.second
                |> List.reverse

        footerDate =
            date "d MMM yyyy"

        -- where the pointer left the strip (`offsetX`, from the strip's
        -- left edge, so with its 4 px padding): past the first or last bar,
        -- the drag reaches that end
        pastEnd x =
            case ( List.head layout.items, List.reverse layout.items |> List.head ) of
                ( Just l, Just r ) ->
                    if x <= 4 + l.x then
                        Just (pointAt l (startOf l))

                    else if x >= 4 + r.x + r.w then
                        Just (pointAt r (endOf r))

                    else
                        Nothing

                _ ->
                    Nothing

        drawingArea attrs =
            div (css [ Css.position Css.relative, Css.width (Css.px stripWidth), Css.height (Css.pct 100) ] :: attrs)
    in
    case ( List.head buckets, List.reverse buckets |> List.head ) of
        ( Just first, Just last ) ->
            div []
                [ div
                    [ testId "gs-filter-strip"
                    , stopPropagationOn "mouseleave" (Json.Decode.map (\x -> ( msg (GraphFilterMsg.UserLeftStrip (pastEnd x)), True )) (Json.Decode.field "offsetX" Json.Decode.float))
                    , css
                        [ Css.height (Css.px 32)
                        , Css.padding2 Css.zero (Css.px 4)
                        , Css.borderRadius (Css.px 4)
                        , Css.property "background-color" Colors.greyBlue20
                        , Css.property "user-select" "none"

                        -- a drag picks a period (Adva, 2026-12-01)
                        , Css.property "cursor" "ew-resize"
                        ]
                    ]
                    [ drawingArea [] (catcher :: rangeFill ++ baseline extent ++ List.map view layout.items ++ rangeEdges) ]
                , if List.isEmpty gapDates then
                    text ""

                  else
                    div [ testId "gs-filter-strip-dates", css [ Css.height (Css.px 13), Css.padding2 Css.zero (Css.px 4), Css.marginTop (Css.px 3), Css.fontSize (Css.px 10), Css.property "color" Colors.greyBlue500 ] ]
                        [ drawingArea [] gapDates ]
                , div
                    [ css
                        [ Css.displayFlex
                        , Css.property "gap" "8px"
                        , Css.marginTop (Css.px 4)
                        , Css.fontSize (Css.px 11)
                        , Css.property "color" Colors.greyBlue500
                        , Css.whiteSpace Css.noWrap
                        ]
                    ]
                    [ span [ testId "gs-filter-strip-first" ] [ text (footerDate first.period.from) ]
                    , span [ css [ Css.flexGrow (Css.num 1), Css.textAlign Css.center ] ]
                        [ if clears then
                            Locale.text vc.locale "click to clear"

                          else if f.timeMode == OneDay then
                            Locale.text vc.locale "click a day"

                          else
                            Locale.text vc.locale "drag to pick a period"
                        ]
                    , span [ testId "gs-filter-strip-last" ] [ text (footerDate last.period.until) ]
                    ]
                ]

        _ ->
            text ""


{-| The length of a fold, rounded to the nearest unit (4.9 months reads
"5 months"). Folds are at least four weeks long, so the units are always
plural.
-}
gapLength : View.Config -> Int -> String
gapLength vc days =
    let
        in_ per unit =
            String.fromInt (round (toFloat days / per)) ++ " " ++ unit
    in
    if days < 60 then
        in_ 7 (Locale.string vc.locale "weeks")

    else if days < 730 then
        in_ 30.44 (Locale.string vc.locale "months")

    else
        in_ 365.25 (Locale.string vc.locale "years")


{-| Rough width of a 10 px label, enough to keep dates apart.
-}
labelWidth : String -> Float
labelWidth label =
    toFloat (String.length label) * 5.4


tipClass : String
tipClass =
    "gs-filter-strip-tip"


{-| The strip's own tooltip, shown on hover at once (the browser's `title`
is slow and often does not show): the generated "Strip tooltip" (Graph
filters frame), its date line first, then the transfers; a fold's tooltip
has only one line. It opens above the item, centred, but starts or ends at
the item near the strip's edges.
-}
tooltip : Bool -> Float -> List String -> Html Msg
tooltip shown centre lines =
    let
        ( first, second ) =
            case lines of
                l1 :: l2 :: _ ->
                    ( l1, Just l2 )

                [ l1 ] ->
                    ( l1, Nothing )

                [] ->
                    ( "", Nothing )
    in
    GraphFilters.stripTooltipWithAttributes
        { root =
            [ HA.class tipClass
            , testId "gs-filter-strip-tip"
            , css
                [ if shown then
                    Css.batch []

                  else
                    Css.display Css.none
                , Css.position Css.absolute
                , Css.bottom (Css.calc (Css.pct 100) Css.plus (Css.px 6))
                , if centre < 70 then
                    Css.left Css.zero

                  else if centre > stripWidth - 70 then
                    Css.right Css.zero

                  else
                    Css.batch [ Css.left (Css.pct 50), Css.transform (Css.translateX (Css.pct -50)) ]
                , Css.zIndex (Css.int 10)
                , Css.property "pointer-events" "none"
                ]
            ]
        , date = []
        , transfers =
            if second == Nothing then
                [ css [ Css.display Css.none ] ]

            else
                []
        }
        { root = { date = first, transfers = Maybe.withDefault "" second } }
