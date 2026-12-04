module View.Pathfinder.Halo exposing (edge, node)

{-| The highlight of a selected or hovered element on the Pathfinder graph: a
light blue halo with a thin blue rim, as in the design prototype. Nodes and
edges share it, so a selection reads the same everywhere. Search matches get
none: the nodes that do not match are greyed out.

Drawn here rather than by the generated node and edge components: their own
highlight layers sit above the cluster ring (nodes) and carry the edge's
gradient (edges). The node halo is the Figma component "Selection halo"
(frame "Selection look"); swap it in once that frame is generated.

-}

import Css
import Svg.Styled exposing (Attribute, Svg, ellipse, path)
import Svg.Styled.Attributes exposing (css, cx, cy, rx, ry)
import Theme.Colors as Colors


fill : String
fill =
    Colors.blue100


rim : String
rim =
    Colors.blue400


{-| Width of the rim on each side of a halo.
-}
rimWidth : Float
rimWidth =
    1.5


{-| A round halo of radius `radius` around ( x, y ), to draw behind a node.
-}
node : { x : Float, y : Float, radius : Float } -> Svg msg
node { x, y, radius } =
    ellipse
        [ cx (String.fromFloat x)
        , cy (String.fromFloat y)
        , rx (String.fromFloat radius)
        , ry (String.fromFloat radius)
        , css
            [ Css.property "fill" fill
            , Css.property "stroke" rim
            , Css.property "stroke-width" (String.fromFloat rimWidth)
            ]
        ]
        []


{-| The halo along an edge, `width` wide: a light blue band below the edge's
own line, without a rim. Subtler than on nodes, as in the design prototype,
where a focused edge only glows. Takes the edge's path (`d`).
-}
edge : Float -> Attribute msg -> List (Svg msg)
edge width d =
    [ path
        [ d
        , css
            [ Css.property "fill" "none" |> Css.important
            , Css.property "stroke" fill
            , Css.property "stroke-width" (String.fromFloat width)
            , Css.property "stroke-linecap" "round"
            ]
        ]
        []
    ]
