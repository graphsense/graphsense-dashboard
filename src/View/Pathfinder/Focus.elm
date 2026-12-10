module View.Pathfinder.Focus exposing (chips, icon, iconWithColor)

{-| Focus mode in the status row, on the same line as the filter chips: a
chip like theirs saying what is in focus, the time option and Clear.
Nothing while focus is off.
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
import Svg.Styled as Svg
import Svg.Styled.Attributes as SA
import Theme.Colors as Colors
import Theme.Html.Buttons as Buttons
import Theme.Html.GraphFilters as GraphFilters
import Util.Checkbox as Checkbox
import Util.View exposing (onClickWithStop, testId, truncateLongIdentifier)
import View.Button as Button
import View.Locale as Locale


chips : View.Config -> Pathfinder.Model -> Html Msg
chips vc model =
    case ( model.focus, model.highlighting.focus ) of
        ( Just f, Just r ) ->
            div
                [ testId "gs-focus-status"
                , css
                    [ Css.displayFlex
                    , Css.alignItems Css.center
                    , Css.flexWrap Css.wrap
                    , Css.property "gap" "8px"
                    , Css.property "pointer-events" "all"
                    , Css.fontSize (Css.px 12)
                    ]
                ]
                [ GraphFilters.filterChipWithAttributes
                    (GraphFilters.filterChipAttributes
                        |> Rs.s_root [ testId "gs-focus-chip" ]
                        |> Rs.s_remove
                            [ css [ Css.cursor Css.pointer ]
                            , HA.title (Locale.string vc.locale "Leave focus")
                            , onClickWithStop UserClickedExitFocus
                            ]
                    )
                    { root = { label = Locale.string vc.locale "Focus" ++ ":", value = summaryText vc r.summary } }
                , if model.config.tracingMode == TransactionTracingMode then
                    afterArrivalOption vc f.afterArrival

                  else
                    Html.text ""
                , Button.defaultConfig
                    |> Rs.s_text (Locale.string vc.locale "Clear")
                    |> Rs.s_onClick (Just UserClickedExitFocus)
                    |> Rs.s_onClickWithStop True
                    |> Rs.s_size Buttons.ButtonSizeSmall
                    |> Button.linkButtonBlue vc
                ]

        _ ->
            Html.text ""


afterArrivalOption : View.Config -> Bool -> Html Msg
afterArrivalOption vc on =
    div
        [ css
            [ Css.displayFlex
            , Css.alignItems Css.center
            , Css.property "gap" "4px"
            , Css.property "color" Colors.greyBlue500
            ]
        , testId "gs-focus-after-arrival"
        ]
        [ Checkbox.checkbox
            { state = Checkbox.stateFromBool on
            , size = Checkbox.smallSize
            , msg = Just UserToggledFocusAfterArrival
            }
            []
        , span [] [ Locale.text vc.locale "Only transfers after funds arrived" ]
        ]


summaryText : View.Config -> Summary -> String
summaryText vc summary =
    case summary of
        Around { downstream, upstream } ->
            Locale.interpolated vc.locale "{0} downstream · {1} upstream" [ String.fromInt downstream, String.fromInt upstream ]

        Between { from, to } ->
            Locale.interpolated vc.locale "paths from {0} to {1}" [ name from, name to ]

        NoFlowBetween a b ->
            Locale.interpolated vc.locale "no flow between {0} and {1}" [ name a, name b ]


name : Id -> String
name =
    Id.id >> truncateLongIdentifier


{-| Hand-drawn until the design library has a focus icon (then generated
from Figma): four corner brackets around a small circle, in the size and
colour of the generated small icons (24 px, 12 px glyph).
-}
icon : Html msg
icon =
    iconWithColor "var(--c-sidebarNeutral)"


{-| The icon in another stroke colour (the toolbar draws its icons grey).
-}
iconWithColor : String -> Html msg
iconWithColor color =
    div [ css [ Css.position Css.relative, Css.width (Css.px 24), Css.height (Css.px 24) ] ]
        [ Svg.svg
            [ SA.width "24", SA.height "24", SA.viewBox "0 0 24 24" ]
            [ Svg.g
                [ SA.transform "translate(6, 6)"
                , SA.fill "none"
                , SA.strokeWidth "0.95"
                , SA.strokeLinecap "round"
                , SA.css [ Css.property "stroke" color ]
                ]
                [ Svg.path [ SA.d "M0.5 3.5V0.5H3.5M8.5 0.5H11.5V3.5M11.5 8.5V11.5H8.5M3.5 11.5H0.5V8.5" ] []
                , Svg.circle [ SA.cx "6", SA.cy "6", SA.r "2" ] []
                ]
            ]
        ]
