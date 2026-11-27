module View.Pathfinder.Tx.Utxo exposing (RenderLevel(..), edge, view)

import Animation as A
import Color
import Components.Tooltip as Tooltip
import Config.Pathfinder as Pathfinder exposing (HideForExport(..))
import Config.View as View
import Css
import Dict
import Html.Styled.Attributes as Html
import Html.Styled.Events exposing (onMouseLeave)
import Init.Pathfinder.Id as Id
import Json.Decode
import Json.Encode
import Maybe.Extra
import Model.Currency exposing (Currency(..))
import Model.Graph.Coords as Coords
import Model.Pathfinder exposing (unit)
import Model.Pathfinder.ContextMenu as ContextMenu
import Model.Pathfinder.DetailLevel as DetailLevel exposing (DetailLevel(..))
import Model.Pathfinder.Id as Id exposing (Id)
import Model.Pathfinder.Tx exposing (..)
import Msg.Pathfinder exposing (Msg(..))
import RecordSetter exposing (s_subtract, s_txNode)
import Svg.Styled exposing (..)
import Svg.Styled.Attributes exposing (..)
import Svg.Styled.Events exposing (..)
import Svg.Styled.Keyed as Keyed
import Theme.Colors as Colors
import Theme.Svg.GraphComponents as GraphComponents
import Theme.Svg.Icons as Icons
import Tuple exposing (pair, second)
import Util.Annotations as Annotations exposing (annotationToAttrAndLabel)
import Util.Data as Data
import Util.Graph exposing (decodeCoords, translate)
import Util.Tooltip
import Util.TooltipType
import Util.View exposing (ifTrue, onClickWithStop)
import View.Locale as Locale
import View.Pathfinder.Tx.Path exposing (labelsSep, pickPathFunction)
import View.Pathfinder.Tx.Utils exposing (signX, toPosition)


view : View.Config -> Pathfinder.Config -> DetailLevel -> Tx -> UtxoTx -> Maybe Annotations.AnnotationItem -> Svg Msg
view vc pc level tx utxo annotation =
    let
        id =
            tx.id

        full =
            DetailLevel.forNode (tx.hovered || tx.selected) level == Full

        showTimestamp =
            vc.showTimestampOnTxEdge && full

        showHash =
            vc.showHash && full

        colorFinal =
            annotation
                |> Maybe.andThen .color
                |> Maybe.map Color.toCssString
                |> Maybe.Extra.or
                    (tx.conversionType
                        |> Maybe.map
                            (\ct ->
                                case ct of
                                    InputLegConversion ->
                                        Colors.pathIn

                                    OutputLegConversion ->
                                        Colors.pathOut
                            )
                    )
                -- the selection ring: an annotation's or a swap leg's colour,
                -- else none: the light halo alone, subtle as in the
                -- design prototype (design review 2026-11-27)
                |> Maybe.withDefault Colors.blue100

        anyIsNotVisible =
            Dict.toList
                >> List.any (second >> .address >> (==) Nothing)

        fd =
            GraphComponents.txNodeUtxoTransparentEllipse_details

        adjX =
            fd.x + fd.width / 2

        adjY =
            fd.y + fd.height / 2

        offset =
            8
                + (if showTimestamp then
                    0

                   else
                    -GraphComponents.txNodeUtxoTxText_details.height
                  )
                + offsetTxHash

        offsetTxHash =
            if showHash then
                0

            else
                -GraphComponents.txNodeUtxoTxHash_details.renderedHeight

        t =
            Data.timestampToPosix utxo.raw.timestamp

        ( annAttr, label ) =
            annotation
                |> Maybe.map
                    (annotationToAttrAndLabel vc
                        tx
                        GraphComponents.txNodeUtxo_details
                        offset
                        UserOpensTxAnnotationDialog
                    )
                |> Maybe.withDefault ( [], [] )

        isCoinjoinTx =
            isRawCoinJoin utxo.raw

        txNodeNeutralInstance =
            if isCoinjoinTx then
                GraphComponents.txNodeTypeMixingWithAttributes
                    (GraphComponents.txNodeTypeMixingAttributes
                        |> s_subtract annAttr
                    )
                    {}

            else
                GraphComponents.txNodeTypeNeutralWithAttributes
                    (GraphComponents.txNodeTypeNeutralAttributes
                        |> s_txNode annAttr
                    )
                    {}

        txNodeUtxoAttrs =
            GraphComponents.txNodeUtxoAttributes
    in
    g
        [ translate
            ((tx.x + tx.dx) * unit - adjX)
            ((A.animate tx.clock tx.y + tx.dy) * unit - adjY)
            |> transform
        , A.animate tx.clock tx.opacity
            |> String.fromFloat
            |> opacity
        , tx.selected
            |> Json.Encode.bool
            |> Json.Encode.encode 0
            |> Html.attribute "data-selected"
        , UserMovesMouseOverTx id
            |> onMouseOver
        , UserMovesMouseOutTx id
            |> onMouseLeave
        ]
        (GraphComponents.txNodeUtxoWithAttributes
            { txNodeUtxoAttrs
                | root =
                    [ UserClickedTx id |> onClickWithStop
                    , UserPushesLeftMouseButtonOnUtxoTx id
                        |> Util.Graph.mousedown
                    , css [ Css.cursor Css.pointer ]
                    , Id.toString id
                        |> Svg.Styled.Attributes.id
                    , decodeCoords Coords.Coords
                        |> Json.Decode.map (\c -> ( UserOpensContextMenu c (ContextMenu.TransactionContextMenu id), True ))
                        |> preventDefaultOn "contextmenu"
                    ]
                        ++ tooltipAttributes vc tx.id utxo
                , highlightEllipse =
                    -- a soft light blue halo; a rim only in an annotation's colour
                    -- (design review 2026-11-27); the rim keeps an annotation's colour
                    [ rx "11"
                    , ry "11"
                    , css
                        [ Css.property "fill" Colors.blue100 |> Css.important
                        , Css.property "stroke" colorFinal |> Css.important
                        , Css.property "stroke-width" "1" |> Css.important
                        ]
                    ]
                , date =
                    [ translate 0 offsetTxHash |> transform ]
                , time =
                    [ translate 0 offsetTxHash |> transform ]
            }
            { root =
                { hasMultipleInOutputs = anyIsNotVisible utxo.inputs || anyIsNotVisible utxo.outputs
                , highlightVisible = pc.hideForExport /= Exporting True && (tx.selected || tx.hovered)
                , txHash = Util.View.truncateLongIdentifier utxo.raw.txHash |> ifTrue showHash
                , date = Locale.timestampDateUniform vc.locale t |> ifTrue showTimestamp
                , time = Locale.timestampTimeUniform vc.locale vc.showTimeZoneOffset t |> ifTrue showTimestamp
                , timestampVisible = showTimestamp || showHash
                , startingPointVisible = tx.isStartingPoint
                }
            , iconsNodeMarker =
                { variant =
                    -- no marker for the selection, the ring shows it
                    -- (design review 2026-11-27)
                    if tx.isStartingPoint then
                        Icons.iconsNodeMarkerPurposeStartingPoint {}

                    else
                        text ""
                }
            , txNode =
                { variant = txNodeNeutralInstance
                }
            }
            :: label
        )


type RenderLevel
    = Label
    | Edge


edge : View.Config -> Pathfinder.Config -> RenderLevel -> UtxoTx -> Tx -> Maybe Annotations.AnnotationItem -> Svg Msg
edge vc pc level utxo tx annotation =
    let
        assetToValue asset =
            let
                fmt c =
                    Locale.currency c vc.locale asset
            in
            String.join labelsSep <|
                -- join to make lazyable
                if vc.showBothValues then
                    [ fmt Coin
                    , fmt (Fiat vc.preferredFiatCurrency)
                    ]

                else
                    [ fmt (View.toCurrency vc) ]

        toValues =
            Dict.toList
                >> List.filterMap
                    (\( id, { values, address } ) ->
                        case level of
                            Label ->
                                address
                                    |> Maybe.map
                                        (values
                                            |> pair { network = Id.network id, asset = Id.network id }
                                            |> List.singleton
                                            |> assetToValue
                                            |> pair
                                        )

                            Edge ->
                                -- on edge level label is empty
                                address |> Maybe.map (pair "")
                    )

        outputValues =
            utxo.outputs
                |> toValues

        inputValues =
            utxo.inputs
                |> toValues

        fd =
            GraphComponents.addressNodeNodeFrame_details

        rad =
            fd.width / 2

        txRad =
            GraphComponents.txNodeTypeNeutralTxNode_details.width / 2

        txPos =
            tx |> toPosition

        txId =
            Id.init utxo.raw.currency utxo.raw.txHash

        color =
            annotation
                |> Maybe.andThen .color
                |> Maybe.map Color.toCssString

        isConversionLeg =
            Maybe.Extra.isJust tx.conversionType

        colorFinal =
            color
                |> Maybe.Extra.or
                    (tx.conversionType
                        |> Maybe.map
                            (\ct ->
                                case ct of
                                    InputLegConversion ->
                                        Colors.pathIn

                                    OutputLegConversion ->
                                        Colors.pathOut
                            )
                    )

        highlight =
            pc.hideForExport /= Exporting True && (tx.hovered || tx.selected)
    in
    (inputValues
        |> List.map
            (\( values, address ) ->
                let
                    fromPos =
                        address |> toPosition

                    sign =
                        signX fromPos txPos
                in
                ( Id.toString address.id
                , pickPathFunction False
                    highlight
                    colorFinal
                    isConversionLeg
                    values
                    (fromPos.x * unit + (rad * sign))
                    (fromPos.y * unit)
                    (txPos.x * unit - (txRad * sign))
                    (txPos.y * unit)
                    (A.animate tx.clock tx.opacity)
                )
            )
    )
        ++ (outputValues
                |> List.map
                    (\( values, address ) ->
                        let
                            toPos =
                                address |> toPosition

                            sign =
                                signX txPos toPos
                        in
                        ( Id.toString address.id
                        , pickPathFunction True
                            highlight
                            colorFinal
                            isConversionLeg
                            values
                            (txPos.x * unit + (txRad * sign))
                            (txPos.y * unit)
                            (toPos.x * unit - (rad * sign))
                            (toPos.y * unit)
                            (A.animate address.clock address.opacity)
                        )
                    )
           )
        |> Keyed.node "g"
            [ txId
                |> UserMovesMouseOverTx
                |> onMouseOver
            , txId
                |> UserMovesMouseOutTx
                |> onMouseLeave
            , txId
                |> UserClickedTx
                |> onClickWithStop
            ]
        |> List.singleton
        |> g (tooltipEventHandlers vc tx.id utxo)


tooltipAttributes : View.Config -> Id -> UtxoTx -> List (Attribute Msg)
tooltipAttributes vc id utxo =
    Util.TooltipType.UtxoTx utxo
        |> Tooltip.attributes (Id.toString id)
            (Util.Tooltip.tooltipConfig vc TooltipMsg
                |> Tooltip.withOpenDelay 100
            )


tooltipEventHandlers : View.Config -> Id -> UtxoTx -> List (Attribute Msg)
tooltipEventHandlers vc id utxo =
    Util.TooltipType.UtxoTx utxo
        |> Tooltip.eventHandlers (Id.toString id)
            (Util.Tooltip.tooltipConfig vc TooltipMsg
                |> Tooltip.withOpenDelay 100
            )
