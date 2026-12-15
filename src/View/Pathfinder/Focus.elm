module View.Pathfinder.Focus exposing (chips)

{-| Focus mode in the status row under the toolbar, before the filter chips:
a chip like theirs saying what is in focus, with the "in time order" switch
inside it (transaction mode only). The row's
"Clear all" leaves focus too. Nothing while focus is off.
-}

import Config.Pathfinder exposing (TracingMode(..))
import Config.View as View
import Css
import Html.Styled as Html exposing (Html, div, span)
import Html.Styled.Attributes as HA exposing (css)
import Model.Pathfinder as Pathfinder
import Model.Pathfinder.Focus exposing (Summary(..))
import Model.Pathfinder.Id as Id exposing (Id)
import Msg.Pathfinder exposing (Msg(..))
import RecordSetter as Rs
import Theme.Colors as Colors
import Theme.Html.GraphFilters as GraphFilters
import Theme.Html.SelectionControls exposing (SwitchSize(..))
import Util.View exposing (onClickWithStop, testId, truncateLongIdentifier)
import View.Controls as Controls
import View.Locale as Locale


chips : View.Config -> Pathfinder.Model -> List (Html Msg)
chips vc model =
    case ( model.focus, model.highlighting.focus ) of
        ( Just f, Just r ) ->
            let
                summary =
                    span [] [ Html.text (summaryText vc r.summary) ]

                -- the time-order option is part of the chip: it changes
                -- what focus counts, it is not a filter of its own
                value =
                    if model.config.tracingMode == TransactionTracingMode then
                        div
                            [ css
                                (GraphFilters.filterChipValue_details.styles
                                    ++ [ Css.displayFlex
                                       , Css.alignItems Css.center
                                       , Css.property "gap" "6px"
                                       ]
                                )
                            ]
                            [ summary
                            , span [ css [ Css.property "color" Colors.greyBlue500 ] ] [ Html.text "·" ]
                            , timeOrderOption vc f.afterArrival
                            ]

                    else
                        div [ css GraphFilters.filterChipValue_details.styles ] [ summary ]
            in
            [ GraphFilters.filterChipWithInstances
                (GraphFilters.filterChipAttributes
                    |> Rs.s_root [ testId "gs-focus-chip" ]
                    |> Rs.s_remove
                        [ css [ Css.cursor Css.pointer ]
                        , HA.title (Locale.string vc.locale "Leave focus")
                        , onClickWithStop UserClickedExitFocus
                        ]
                )
                (GraphFilters.filterChipInstances |> Rs.s_value (Just value))
                { root = { label = Locale.string vc.locale "Focus" ++ ":", value = "" } }
            ]

        _ ->
            []


{-| A small switch and "keep time order" inside the focus chip. The tooltip
says exactly what it does (see `Model.Pathfinder.Focus`).
-}
timeOrderOption : View.Config -> Bool -> Html Msg
timeOrderOption vc on =
    span
        [ css
            [ Css.displayFlex
            , Css.alignItems Css.center
            , Css.property "gap" "4px"
            , Css.cursor Css.pointer
            ]
        , testId "gs-focus-after-arrival"
        , HA.title (Locale.string vc.locale "focus-time-order-hint")
        , onClickWithStop UserToggledFocusAfterArrival
        ]
        [ Controls.toggle
            { size = SwitchSizeSmall
            , selected = on
            , disabled = False
            , msg = UserToggledFocusAfterArrival
            }
        , span [] [ Locale.text vc.locale "keep time order" ]
        ]


summaryText : View.Config -> Summary -> String
summaryText vc summary =
    let
        count one many n =
            if n == 1 then
                Locale.string vc.locale one

            else
                Locale.interpolated vc.locale many [ String.fromInt n ]
    in
    case summary of
        Around { downstream, upstream } ->
            -- where the money came from, then where it went (design review
            -- 2026-12-11: plainer than up- and downstream)
            count "1 source" "{0} sources" upstream ++ " · " ++ count "1 destination" "{0} destinations" downstream

        Between { from, to } ->
            Locale.interpolated vc.locale "paths from {0} to {1}" [ name from, name to ]

        NoFlowBetween a b ->
            Locale.interpolated vc.locale "no flow between {0} and {1}" [ name a, name b ]


name : Id -> String
name =
    Id.id >> truncateLongIdentifier
