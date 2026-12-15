module View.Pathfinder.Tx.AccountTx exposing (edge, view)

import Animation as A
import Color
import Components.Tooltip as Tooltip
import Config.Pathfinder as Pathfinder exposing (HideForExport(..))
import Config.View as View
import Css
import Html.Styled.Attributes as Html
import Html.Styled.Events exposing (onMouseLeave)
import Init.Pathfinder.Id as Id
import Json.Decode
import Json.Encode
import Maybe.Extra
import Model.Currency exposing (Currency(..), asset)
import Model.Graph.Coords as Coords
import Model.Pathfinder exposing (unit)
import Model.Pathfinder.ContextMenu as ContextMenu
import Model.Pathfinder.DetailLevel as DetailLevel exposing (DetailLevel(..))
import Model.Pathfinder.Id as Id exposing (Id)
import Model.Pathfinder.Tx exposing (..)
import Msg.Pathfinder exposing (Msg(..))
import RecordSetter exposing (s_txNode)
import Svg.Styled exposing (..)
import Svg.Styled.Attributes exposing (..)
import Svg.Styled.Events exposing (..)
import Svg.Styled.Keyed as Keyed
import Theme.Colors as Colors
import Theme.Svg.GraphComponents as GraphComponents exposing (txNodeEthAttributes)
import Theme.Svg.Icons as Icons
import Util.Annotations as Annotations exposing (annotationToAttrAndLabel)
import Util.Data as Data
import Util.Graph exposing (decodeCoords, translate)
import Util.Tooltip
import Util.TooltipType
import Util.View exposing (ifTrue, onClickWithStop, testId, testKey)
import View.Locale as Locale
import View.Pathfinder.Halo as Halo
import View.Pathfinder.Tx.Path exposing (pickPathFunction)
import View.Pathfinder.Tx.Utils exposing (signX, toPosition)


view : View.Config -> Pathfinder.Config -> DetailLevel -> Tx -> AccountTx -> Maybe Annotations.AnnotationItem -> Svg Msg
view vc pc level tx accTx annotation =
    let
        full =
            DetailLevel.forNode (tx.hovered || tx.selected) level == Full

        showTimestamp =
            vc.showTimestampOnTxEdge && full

        showHash =
            vc.showHash && full

        fd =
            GraphComponents.txNodeEthTransparentEllipse_details

        adjX =
            fd.x + fd.width / 2

        adjY =
            fd.y + fd.height / 2

        offsetSecondValue =
            if vc.showBothValues then
                0

            else
                -GraphComponents.txNodeEthSecondValue_details.renderedHeight - 2

        offsetTxHash =
            if showHash then
                0

            else
                -GraphComponents.txNodeEthTxHash_details.renderedHeight + 2

        offset =
            2
                + (if showTimestamp then
                    3

                   else
                    -GraphComponents.txNodeEthTimestamp_details.height + 4
                  )
                + offsetTxHash
                + offsetSecondValue

        ( annAttr, label ) =
            annotation
                |> Maybe.map
                    (annotationToAttrAndLabel vc
                        tx
                        GraphComponents.txNodeEth_details
                        offset
                        UserOpensTxAnnotationDialog
                    )
                |> Maybe.withDefault ( [], [] )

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

        t =
            Data.timestampToPosix accTx.raw.timestamp

        ( firstValue, secondValue ) =
            let
                fmt c =
                    Locale.currency c vc.locale [ ( asset accTx.raw.network accTx.raw.currency, accTx.value ) ]
            in
            if not full then
                ( "", "" )

            else if vc.showBothValues then
                ( fmt Coin
                , fmt (Fiat vc.preferredFiatCurrency)
                )

            else
                ( fmt (View.toCurrency vc)
                , ""
                )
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
        , UserMovesMouseOverTx tx.id
            |> onMouseOver
        , UserMovesMouseOutTx tx.id
            |> onMouseLeave
        ]
        (GraphComponents.txNodeEthWithAttributes
            { txNodeEthAttributes
                | root =
                    [ UserClickedTx tx.id |> onClickWithStop
                    , UserPushesLeftMouseButtonOnUtxoTx tx.id
                        |> Util.Graph.mousedown
                    , css [ Css.cursor Css.pointer ]
                    , Id.toString tx.id
                        |> Svg.Styled.Attributes.id
                    , decodeCoords Coords.Coords
                        |> Json.Decode.map (\c -> ( UserOpensContextMenu c (ContextMenu.TransactionContextMenu tx.id), True ))
                        |> preventDefaultOn "contextmenu"
                    ]
                        ++ tooltipAttributes vc tx.id accTx
                , highlightEllipse =
                    -- a soft light blue halo; a rim only in an annotation's colour
                    -- (design review 2026-11-27); the rim keeps an annotation's colour
                    Halo.txHighlight colorFinal
                , timestamp =
                    [ translate 0 offsetSecondValue |> transform ]
                , date =
                    [ translate 0 offsetTxHash |> transform ]
                , time =
                    [ translate 0 offsetTxHash |> transform ]
            }
            { root =
                { highlightVisible = pc.hideForExport /= Exporting True && (tx.selected || tx.hovered)
                , txHash = Util.View.truncateLongIdentifier ("0x" ++ accTx.raw.txHash) |> ifTrue showHash
                , date = Locale.timestampDateUniform vc.locale t |> ifTrue showTimestamp
                , time = Locale.timestampTimeUniform vc.locale vc.showTimeZoneOffset t |> ifTrue showTimestamp
                , firstValue = firstValue
                , secondValue = secondValue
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
                { variant =
                    GraphComponents.txNodeTypeNeutralWithAttributes
                        (GraphComponents.txNodeTypeNeutralAttributes
                            |> s_txNode annAttr
                        )
                        {}
                }
            }
            :: label
        )


tooltipAttributes : View.Config -> Id -> AccountTx -> List (Attribute Msg)
tooltipAttributes vc id accTx =
    Util.TooltipType.AccountTx accTx
        |> Tooltip.attributes (Id.toString id)
            (Util.Tooltip.tooltipConfig vc TooltipMsg
                |> Tooltip.withOpenDelay 100
            )


tooltipEventHandlers : View.Config -> Id -> AccountTx -> List (Attribute Msg)
tooltipEventHandlers vc id accTx =
    Util.TooltipType.AccountTx accTx
        |> Tooltip.eventHandlers (Id.toString id)
            (Util.Tooltip.tooltipConfig vc TooltipMsg
                |> Tooltip.withOpenDelay 100
            )


edge : View.Config -> Pathfinder.Config -> AccountTx -> Tx -> Maybe Annotations.AnnotationItem -> Svg Msg
edge vc pc account tx annotation =
    let
        radTx =
            GraphComponents.txNodeTypeNeutralTxNode_details.width / 2

        radA =
            GraphComponents.addressNodeNodeFrame_details.width / 2

        isConversionLeg =
            Maybe.Extra.isJust tx.conversionType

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

        highlight =
            pc.hideForExport /= Exporting True && (tx.hovered || tx.selected)

        txId =
            Id.init account.raw.network account.raw.identifier

        txPos =
            tx |> toPosition

        -- A leg is drawn for each end that is on the graph, as for a utxo tx:
        -- a tx whose sender was not handed over to a new tab (or was deleted)
        -- still shows its edge to the receiver, and the other way round.
        leftLeg =
            account.fromAddress
                |> Maybe.map
                    (\fro ->
                        let
                            fromPos =
                                fro |> toPosition

                            leftSign =
                                signX fromPos txPos
                        in
                        ( Id.toString txId ++ "in"
                        , pickPathFunction False
                            highlight
                            colorFinal
                            isConversionLeg
                            ""
                            (fromPos.x * unit + (radA * leftSign))
                            (fromPos.y * unit)
                            (txPos.x * unit - (radTx * leftSign))
                            (txPos.y * unit)
                            (A.animate tx.clock tx.opacity)
                        )
                    )

        rightLeg =
            account.toAddress
                |> Maybe.map
                    (\too ->
                        let
                            toPos =
                                too |> toPosition

                            rightSign =
                                signX txPos toPos
                        in
                        ( Id.toString txId ++ "out"
                        , pickPathFunction True
                            highlight
                            colorFinal
                            isConversionLeg
                            ""
                            (txPos.x * unit + (radTx * rightSign))
                            (txPos.y * unit)
                            (toPos.x * unit - (radA * rightSign))
                            (toPos.y * unit)
                            (A.animate tx.clock tx.opacity)
                        )
                    )
    in
    case List.filterMap identity [ leftLeg, rightLeg ] of
        [] ->
            text ""

        legs ->
            legs
                |> Keyed.node "g"
                    [ testId "gs-account-tx-edge"
                    , testKey (Id.toString tx.id)
                    , txId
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
                |> g (tooltipEventHandlers vc tx.id account)
