module View.Pathfinder.Halo exposing (edge, node, txHighlight)

{-| The highlight of a selected or hovered element on the Pathfinder graph: a
light blue halo with a thin blue rim, as in the design prototype. Nodes and
edges share it, so a selection reads the same everywhere. Search matches get
none: the nodes that do not match are greyed out.

The node halos are the Figma component "Selection halo" (frame "Selection
look"). An address draws it behind the whole node, because the generated
node's own highlight layer sits above the cluster ring; a tx restyles its
generated highlight ellipse with it. The edge glow stays drawn here: Figma
would generate a fixed vector.

-}

import Css
import Svg.Styled exposing (Attribute, Svg, g, path)
import Svg.Styled.Attributes exposing (css, rx, ry, transform)
import Theme.Colors as Colors
import Theme.Svg.SelectionLook as SelectionLook


fill : String
fill =
    Colors.blue100


{-| The halo behind an address node, centred on ( x, y ), `nodeHaloSize` across.
-}
node : { x : Float, y : Float } -> Svg msg
node { x, y } =
    let
        d =
            SelectionLook.selectionHaloNodeAddressHalo_details
    in
    g
        [ "translate("
            ++ String.fromFloat x
            ++ " "
            ++ String.fromFloat y
            ++ ") scale("
            ++ String.fromFloat (nodeHaloSize / d.width)
            ++ ") translate("
            ++ String.fromFloat (-d.width / 2)
            ++ " "
            ++ String.fromFloat (-d.height / 2)
            ++ ")"
            |> transform
        ]
        [ SelectionLook.selectionHaloNodeAddress {} ]


{-| The halo's diameter: 62 px, down from 66 (Adva, 2026-12-15: "a tiny bit
smaller"), still outside the cluster ring (54 px, 3 px stroke, 5 px while a
sibling is hovered), which it has to enclose. Figma has 62 px since then too;
scaling to it keeps the size right before and after the next theme refresh.
-}
nodeHaloSize : Float
nodeHaloSize =
    62


{-| Restyles the generated highlight ellipse of a tx node as the tx halo; the
rim takes `rimColor` (an annotation's or a swap leg's colour, else the fill).
-}
txHighlight : String -> List (Attribute msg)
txHighlight rimColor =
    let
        d =
            SelectionLook.selectionHaloNodeTxHalo_details
    in
    [ rx (String.fromFloat (d.width / 2))
    , ry (String.fromFloat (d.height / 2))
    , css (List.map Css.important d.styles)
    , css [ Css.property "stroke" rimColor |> Css.important ]
    ]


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
