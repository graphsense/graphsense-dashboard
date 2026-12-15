module View.Pathfinder.SelectionToolbar exposing (view)

{-| A small toolbar that floats above a multi-selection on the graph, so the
actions for several nodes are visible without knowing the right-click menu
(a "quick actions" bar above the selection; light, not dark).

The actions that exist for a multi-selection: clear, align, annotate, open
in a new tab and remove from the graph. The statistics stay in the side panel
(`View.Pathfinder.SelectionStats`).

-}

import Animation
import Config.View as View
import Css
import Dict
import Html.Styled exposing (Html, text)
import Html.Styled.Attributes exposing (css, title)
import Model.Graph.Coords exposing (BBox)
import Model.Graph.Transform as Transform
import Model.Pathfinder as Pathfinder exposing (unit)
import Model.Pathfinder.ContextMenu exposing (ContextMenuType(..))
import Model.Pathfinder.Selection exposing (MultiSelectOptions(..))
import Msg.Pathfinder exposing (Msg(..))
import RecordSetter as Rs
import Theme.Colors as Colors
import Theme.Html.GraphFilters as GraphFilters
import Util.View exposing (onClickWithStop, testId)
import View.Locale as Locale


{-| Height of the toolbar plus the gap to the selection, in screen pixels.
-}
offsetAbove : Float
offsetAbove =
    56


view : View.Config -> Pathfinder.Model -> List MultiSelectOptions -> BBox -> Html Msg
view vc model selection dim =
    let
        points =
            selection
                |> List.filterMap
                    (\o ->
                        case o of
                            MSelectedAddress id ->
                                Dict.get id model.network.addresses
                                    |> Maybe.map (\a -> { x = (a.x + a.dx) * unit, y = (Animation.getTo a.y + a.dy) * unit, id = id })

                            MSelectedTx id ->
                                Dict.get id model.network.txs
                                    |> Maybe.map (\t -> { x = (t.x + t.dx) * unit, y = (Animation.getTo t.y + t.dy) * unit, id = id })
                    )

        current =
            Transform.getCurrent model.transform

        viewBox =
            Transform.coordsToBBox dim current

        z =
            Transform.getZ model.transform

        toScreen p =
            { x = (p.x - viewBox.x) / z, y = (p.y - viewBox.y) / z }
    in
    case ( List.map .x points, List.map .y points, List.head points ) of
        ( x :: xs, y :: ys, Just first ) ->
            let
                -- above the topmost node, centred over the selection; kept
                -- on screen
                anchor =
                    toScreen
                        { x = (List.foldl min x xs + List.foldl max x xs) / 2
                        , y = List.foldl min y ys - unit
                        }

                left =
                    clamp 12 (dim.width - 12) anchor.x

                top =
                    max 64 (anchor.y - offsetAbove)

                action tid label onClick =
                    [ testId tid
                    , title label
                    , onClickWithStop onClick
                    , css
                        [ Css.cursor Css.pointer
                        , Css.hover [ Css.property "background-color" Colors.greyBlue50 ]
                        ]
                    ]
            in
            GraphFilters.selectionToolbarWithAttributes
                (GraphFilters.selectionToolbarAttributes
                    |> Rs.s_root
                        [ testId "gs-selection-toolbar"
                        , css
                            -- placed over the graph; the generated bar only
                            -- knows its own layout
                            [ Css.position Css.absolute |> Css.important
                            , Css.left (Css.px left) |> Css.important
                            , Css.top (Css.px top) |> Css.important
                            , Css.transform (Css.translateX (Css.pct -50)) |> Css.important
                            , Css.property "pointer-events" "all"
                            , Css.whiteSpace Css.noWrap
                            ]
                        ]
                    |> Rs.s_clear
                        [ testId "gs-selection-toolbar-clear"
                        , title (Locale.string vc.locale "Clear selection")
                        , onClickWithStop UserClosedDetailsView
                        , css
                            [ Css.cursor Css.pointer
                            , Css.hover [ Css.property "background-color" Colors.blue100 ]
                            ]
                        ]
                    |> Rs.s_align (action "gs-selection-toolbar-align" (Locale.string vc.locale "Align horizontally") UserClickedContextMenuAlignHorizontally)
                    |> Rs.s_annotate (action "gs-selection-toolbar-annotate" (Locale.string vc.locale "Annotate") UserToggleAnnotationSettings)
                    |> Rs.s_openInNewTab (action "gs-selection-toolbar-newtab" (Locale.string vc.locale "Open in new tab") (UserClickedContextMenuOpenInNewTab (AddressContextMenu first.id)))
                    |> Rs.s_remove (action "gs-selection-toolbar-delete" (Locale.string vc.locale "Remove from graph") UserClickedToolbarDeleteIcon)
                )
                { root = { count = Locale.interpolated vc.locale "{0} selected" [ String.fromInt (List.length selection) ] } }

        _ ->
            text ""
