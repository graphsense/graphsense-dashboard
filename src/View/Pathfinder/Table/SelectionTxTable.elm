module View.Pathfinder.Table.SelectionTxTable exposing (view)

{-| The selected transactions in the multi-selection panel, as the
transaction table of the address details draws them: the same columns
(timestamp, hash with copy, value), table styles and headings. Only the
checkbox column is left out, every selected transaction is on the graph.
-}

import Basics.Extra exposing (flip)
import Config.View as View
import Css
import Css.Table exposing (styles)
import Html.Styled exposing (Html)
import Html.Styled.Attributes exposing (css)
import Model.Currency exposing (asset)
import Model.Pathfinder.Id as Id
import Model.Pathfinder.SelectionStats exposing (TxRow)
import Msg.Pathfinder exposing (Msg(..))
import RecordSetter as Rs
import Table
import Theme.Html.SidePanelComponents as SidePanelComponents
import Util.View exposing (copyIconPathfinder, truncateLongIdentifierWithLengths)
import View.Pathfinder.PagedTable exposing (customizations)
import View.Pathfinder.Table.Columns as Columns exposing (addHeaderAttributes, applyHeaderCustomizations, initCustomHeaders)


view : View.Config -> List TxRow -> Html Msg
view vc rows =
    -- newest first, as in the address details
    Table.view (config vc) (Table.sortBy timestampTitle True) rows


timestampTitle : String
timestampTitle =
    "Timestamp"


valueTitle : String
valueTitle =
    "Value"


config : View.Config -> Table.Config TxRow Msg
config vc =
    let
        -- as TransactionTable.config
        styles_ =
            styles
                |> Rs.s_headCell
                    (styles.headCell
                        >> flip (++)
                            (SidePanelComponents.sidePanelListHeadCell_details.styles
                                ++ SidePanelComponents.sidePanelListHeadCellPlaceholder_details.styles
                                ++ [ Css.display Css.tableCell ]
                            )
                    )
    in
    Table.customConfig
        { toId = .id >> Id.toString
        , toMsg = \_ -> NoOp
        , columns =
            [ Columns.timestampDateMultiRowColumn vc timestampTitle .timestamp
            , Table.veryCustomColumn
                { name = "Hash"
                , viewData =
                    \row ->
                        Columns.wrapCell Nothing
                            row
                            [ SidePanelComponents.sidePanelListIdentifierCell
                                { root =
                                    { copyIconInstance = copyIconPathfinder vc row.hash
                                    , identifier = truncateLongIdentifierWithLengths 8 4 row.hash
                                    }
                                }
                            ]
                , sorter = Table.unsortable
                }

            -- no flow direction: a selected transaction is neither in nor out
            , Columns.valueColumnWithOptions
                { sortable = False
                , hideCode = False
                , colorFlowDirection = False
                , isOutgoingFn = \_ -> False
                }
                vc
                (\row -> asset (Id.network row.id) row.asset)
                valueTitle
                .values
            ]
        , customizations =
            initCustomHeaders
                |> addHeaderAttributes valueTitle [ css [ Css.textAlign Css.right ] ]
                |> flip (applyHeaderCustomizations styles_ vc) (customizations vc)
        }
