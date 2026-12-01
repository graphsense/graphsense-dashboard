module View.Pathfinder.Table.SelectionTables exposing (AddressRow, addresses, transactions)

{-| The lists of the multi-selection panel, drawn as the tables of the
address details: the same column cells, table styles and headings, full
width.

  - `transactions`: as the transaction table (timestamp, hash with copy,
    value). Without the checkbox column (every selected transaction is on the
    graph) and without flow colours.
  - `addresses`: address with copy, balance (fiat, all assets).

-}

import Basics.Extra exposing (flip)
import Config.View as View
import Css
import Css.Global
import Css.Table exposing (styles)
import Html.Styled exposing (Html)
import Html.Styled.Attributes exposing (css)
import Model.Currency exposing (asset)
import Model.Pathfinder.Id as Id exposing (Id)
import Model.Pathfinder.SelectionStats exposing (TxRow)
import Msg.Pathfinder exposing (Msg(..))
import RecordSetter as Rs
import Table
import Theme.Html.SidePanelComponents as SidePanelComponents
import Util.View exposing (copyIconPathfinder, truncateLongIdentifierWithLengths)
import View.Locale as Locale
import View.Pathfinder.PagedTable exposing (customizations)
import View.Pathfinder.Table.Columns as Columns exposing (addHeaderAttributes, applyHeaderCustomizations, initCustomHeaders)


{-| Sorted as the user picked by the column heads (`Just` state), else
newest first, as in the address details.
-}
transactions : View.Config -> Maybe Table.State -> List TxRow -> Html Msg
transactions vc sort rows =
    Table.view (config vc)
        (sort |> Maybe.withDefault (Table.sortBy timestampTitle True))
        rows


timestampTitle : String
timestampTitle =
    "Timestamp"


valueTitle : String
valueTitle =
    "Value"


{-| The tables run edge to edge; their first column keeps some room on the
left, where the address details' tables have the checkbox. First of type,
not first child: elm-css puts a style span at the start of each row.
-}
withFirstColumnInset : Table.Customizations data Msg -> Table.Customizations data Msg
withFirstColumnInset c =
    { c
        | tableAttrs =
            c.tableAttrs
                ++ [ css
                        [ Css.Global.descendants
                            [ Css.Global.selector "th:first-of-type, td:first-of-type"
                                [ Css.paddingLeft (Css.px 16) |> Css.important ]
                            ]
                        ]
                   ]
    }


{-| Head cells as TransactionTable.config styles them.
-}
headStyles : Css.Table.Styles
headStyles =
    styles
        |> Rs.s_headCell
            (styles.headCell
                >> flip (++)
                    (SidePanelComponents.sidePanelListHeadCell_details.styles
                        ++ SidePanelComponents.sidePanelListHeadCellPlaceholder_details.styles
                        ++ [ Css.display Css.tableCell ]
                    )
            )


config : View.Config -> Table.Config TxRow Msg
config vc =
    Table.customConfig
        { toId = .id >> Id.toString
        , toMsg = UserSortedSelectedTxs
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
                |> flip (applyHeaderCustomizations headStyles vc) (customizations vc)
                |> withFirstColumnInset
        }


type alias AddressRow =
    { id : Id, balance : Maybe Float }


addresses : View.Config -> List AddressRow -> Html Msg
addresses vc rows =
    Table.view (addressConfig vc) (Table.initialSort addressTitle) rows


addressTitle : String
addressTitle =
    "Address"


balanceTitle : String
balanceTitle =
    "Balance"


addressConfig : View.Config -> Table.Config AddressRow Msg
addressConfig vc =
    Table.customConfig
        { toId = .id >> Id.toString
        , toMsg = \_ -> NoOp
        , columns =
            [ Columns.addressColumn vc { name = addressTitle, withCopy = True } (.id >> Id.id)
            , Table.veryCustomColumn
                { name = balanceTitle
                , viewData =
                    \row ->
                        Columns.wrapCell Nothing
                            row
                            [ SidePanelComponents.sidePanelListValueCell
                                { root =
                                    { value =
                                        row.balance
                                            |> Maybe.map (Locale.fiat vc.locale vc.preferredFiatCurrency)
                                            |> Maybe.withDefault "–"
                                    }
                                }
                            ]
                , sorter = Table.unsortable
                }
            ]
        , customizations =
            initCustomHeaders
                |> addHeaderAttributes balanceTitle [ css [ Css.textAlign Css.right ] ]
                |> flip (applyHeaderCustomizations headStyles vc) (customizations vc)
                |> withFirstColumnInset
        }
