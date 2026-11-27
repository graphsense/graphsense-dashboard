module View.Pathfinder.Halo exposing (Look(..), edge, node)

{-| The highlight of a selected or hovered element on the Pathfinder graph: a
light blue halo with a thin blue rim, as in the design prototype. Nodes and
edges share it, so a selection reads the same everywhere.

Drawn here rather than by the generated node and edge components: their own
highlight layers sit above the cluster ring (nodes) and carry the edge's
gradient (edges). Swap for the generated layers once the Figma components
have this look.

-}

import Css
import Svg.Styled exposing (Attribute, Svg, ellipse, path)
import Svg.Styled.Attributes exposing (css, cx, cy, rx, ry)
import Theme.Colors as Colors


{-| The selection itself, or the current match of the on-graph search, which
is fainter and has a dashed rim.
-}
type Look
    = Selected
    | SearchMatch


fill : Look -> String
fill look =
    case look of
        Selected ->
            Colors.blue100

        SearchMatch ->
            Colors.blue50


rim : Look -> String
rim look =
    case look of
        Selected ->
            Colors.blue400

        SearchMatch ->
            Colors.blue500


{-| Width of the rim on each side of a halo.
-}
rimWidth : Float
rimWidth =
    1.5


{-| A round halo of radius `radius` around ( x, y ), to draw behind a node.
-}
node : Look -> { x : Float, y : Float, radius : Float } -> Svg msg
node look { x, y, radius } =
    ellipse
        [ cx (String.fromFloat x)
        , cy (String.fromFloat y)
        , rx (String.fromFloat radius)
        , ry (String.fromFloat radius)
        , css
            ([ Css.property "fill" (fill look)
             , Css.property "stroke" (rim look)
             , Css.property "stroke-width" (String.fromFloat rimWidth)
             ]
                ++ (if look == SearchMatch then
                        [ Css.property "stroke-dasharray" "3 2" ]

                    else
                        []
                   )
            )
        ]
        []


{-| The halo along an edge, `width` wide in total: the rim as a wider stroke,
the band on top of it. Both take the edge's path (`d`), and go below the
edge's own line.
-}
edge : Float -> Attribute msg -> List (Svg msg)
edge width d =
    let
        stroke color w =
            path
                [ d
                , css
                    [ Css.property "fill" "none" |> Css.important
                    , Css.property "stroke" color
                    , Css.property "stroke-width" (String.fromFloat w)
                    , Css.property "stroke-linecap" "round"
                    ]
                ]
                []
    in
    [ stroke (rim Selected) width
    , stroke (fill Selected) (width - 2 * rimWidth)
    ]
