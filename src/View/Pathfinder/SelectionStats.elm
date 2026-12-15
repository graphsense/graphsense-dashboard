module View.Pathfinder.SelectionStats exposing (view)

{-| The side panel for a multi-selection (backlog B006), laid out as in the
design prototype (v3): one block per kind of item, each with its numbers and
a list that opens below them.

  - Addresses: what moved on this graph into, out of and within the
    selection, then the full history of the selected addresses (received,
    sent, balance, active period), and the list of addresses with their
    balance.
  - Transactions: total value and period of the selected transactions, and
    their list.

The lists only show the selection; a Ctrl/Cmd or Shift+click on a node takes
it out. The rows are the generated "Selection stats row"; the blocks, headings
and lists are drawn here until the Figma panel has this layout.

-}

import Config.View as View
import Css
import Css.Global
import Css.Pathfinder exposing (sidePanelMaxHeight)
import Html.Styled exposing (Html, div, text)
import Html.Styled.Attributes exposing (css, title)
import Model.Pathfinder as Pathfinder
import Model.Pathfinder.GraphFilter as GraphFilter
import Model.Pathfinder.Selection exposing (MultiSelectOptions, SelectionList(..))
import Model.Pathfinder.SelectionStats as SelectionStats
import Msg.Pathfinder exposing (Msg(..))
import RecordSetter as Rs
import Theme.Colors as Colors
import Theme.Html.GraphFilters as GraphFilters
import Theme.Html.Icons as Icons
import Theme.Html.SidePanelComponents as SidePanelComponents
import Util.Css exposing (spread)
import Util.Data as Data
import Util.View exposing (onClickWithStop, testId)
import View.Locale as Locale
import View.Pathfinder.Details exposing (dataTab)
import View.Pathfinder.Table.SelectionTables as SelectionTables


view : View.Config -> Pathfinder.Model -> List MultiSelectOptions -> Html Msg
view vc model selection =
    let
        stats =
            SelectionStats.compute vc.preferredFiatCurrency selection model.network

        money =
            Locale.fiat vc.locale vc.preferredFiatCurrency

        day =
            Data.timestampToPosix >> Locale.timestampDateUniform vc.locale

        period first last =
            case ( first, last ) of
                ( Just f, Just l ) ->
                    if day f == day l then
                        day f

                    else
                        day f ++ " – " ++ day l

                _ ->
                    "–"

        count n one many =
            if n == 1 then
                one

            else
                many

        summary =
            List.filterMap identity
                [ if stats.addresses > 0 then
                    Just (count stats.addresses (Locale.string vc.locale "1 address") (Locale.interpolated vc.locale "{0} addresses" [ String.fromInt stats.addresses ]))

                  else
                    Nothing
                , if stats.txs > 0 then
                    Just (count stats.txs (Locale.string vc.locale "1 transaction") (Locale.interpolated vc.locale "{0} transactions" [ String.fromInt stats.txs ]))

                  else
                    Nothing
                , if stats.clusters > 0 then
                    Just (count stats.clusters (Locale.string vc.locale "1 cluster") (Locale.interpolated vc.locale "{0} clusters" [ String.fromInt stats.clusters ]))

                  else
                    Nothing
                ]
                |> String.join " · "

        isOpen list =
            List.member list model.openSelectionLists

        row label value =
            { label = label, value = value }
    in
    GraphFilters.multiSelectionPanelWithInstances
        (GraphFilters.multiSelectionPanelAttributes
            |> Rs.s_root
                [ testId "gs-selection-stats"
                , css [ sidePanelMaxHeight, Css.marginRight (Css.px 16) ]
                ]
            -- The root is a flex column capped at the window height that
            -- does not scroll itself (one scrollbar, not two): header and
            -- numbers keep their size, the open lists share the height
            -- left and scroll each on its own (`listTab`).
            |> Rs.s_header [ css [ Css.flexShrink (Css.num 0) ] ]
            |> Rs.s_body [ css [ Css.flexShrink (Css.num 0) ] ]
            |> Rs.s_close
                [ testId "gs-selection-stats-close"
                , title (Locale.string vc.locale "Clear selection")
                , css [ Css.cursor Css.pointer ]
                , onClickWithStop UserClosedDetailsView
                ]
            |> Rs.s_onThisGraph [ title (Locale.string vc.locale "Counts only the transfers shown on the graph") ]
            |> Rs.s_fullHistory [ title (Locale.string vc.locale "Every transfer of these addresses, also those not on the graph") ]
            |> Rs.s_into [ title (Locale.string vc.locale "From addresses that are not selected") ]
            |> Rs.s_outOf [ title (Locale.string vc.locale "To addresses that are not selected") ]
            |> Rs.s_within [ title (Locale.string vc.locale "Between the selected addresses") ]
        )
        -- the lists open and close as the details panels' sections
        (GraphFilters.multiSelectionPanelInstances
            |> Rs.s_selectionIcon (Just (Icons.iconsSelectionTool {}))
            |> Rs.s_addressesList
                (Just
                    (listTab "gs-selection-list-addresses"
                        (Locale.string vc.locale "Selected addresses")
                        stats.addresses
                        SelectedAddressesList
                        (if isOpen SelectedAddressesList then
                            Just (SelectionTables.addresses vc stats.addressRows)

                         else
                            Nothing
                        )
                    )
                )
            |> Rs.s_transactionsList
                (Just
                    (listTab "gs-selection-list-txs"
                        (Locale.string vc.locale "Selected transactions")
                        stats.txs
                        SelectedTxsList
                        (if isOpen SelectedTxsList then
                            Just (SelectionTables.transactions vc model.selectedTxsSort stats.txRows)

                         else
                            Nothing
                        )
                    )
                )
        )
        { addressesList = [], transactionsList = [] }
        { root =
            { title = Locale.interpolated vc.locale "{0} selected" [ String.fromInt (stats.addresses + stats.txs) ]
            , summary = summary
            , addressesVisible = stats.addresses > 0
            , addressesTitle = Locale.string vc.locale "Addresses"
            , onThisGraph = Locale.string vc.locale "On this graph"
            , afterFilters = Locale.string vc.locale "after filters"
            , afterFiltersVisible = GraphFilter.isActive model.graphFilter
            , txsBetweenVisible = stats.txsBetween /= Nothing
            , fullHistory = Locale.string vc.locale "Full history"
            , addressesListVisible = stats.addresses > 0
            , transactionsVisible = stats.txs > 0
            , transactionsTitle = Locale.string vc.locale "Transactions"
            , transactionsListVisible = stats.txs > 0
            }
        , into = row (Locale.string vc.locale "Into the selection") (money stats.inflow)
        , outOf = row (Locale.string vc.locale "Out of the selection") (money stats.outflow)
        , within = row (Locale.string vc.locale "Within the selection") (money stats.between)
        , txsBetween =
            row (Locale.string vc.locale "Transactions between the two")
                (stats.txsBetween |> Maybe.map String.fromInt |> Maybe.withDefault "")
        , received = row (Locale.string vc.locale "Received") (money stats.received)
        , sent = row (Locale.string vc.locale "Sent") (money stats.sent)
        , balanceNow = row (Locale.string vc.locale "Balance now") (money stats.balance)
        , active = row (Locale.string vc.locale "Active") (period stats.firstActivity stats.lastActivity)
        , totalValue = row (Locale.string vc.locale "Total value") (money stats.txValue)
        , when = row (Locale.string vc.locale "When") (period stats.txFirst stats.txLast)
        , addressesList = { titleInstance = text "" }
        , transactionsList = { titleInstance = text "" }
        }


{-| A list of the selection as a section of the details panels (as the
transactions of an address): a title row with the count, the list below it
while open.
-}
listTab : String -> String -> Int -> SelectionList -> Maybe (Html Msg) -> Html Msg
listTab tid label count list content =
    div
        [ testId tid
        , css
            (Css.width (Css.pct 100)
                :: (if content == Nothing then
                        []

                    else
                        shrinkWhenOpen
                   )
            )
        ]
        [ dataTab
            { title =
                SidePanelComponents.sidePanelListHeaderTitleWithNumberWithAttributes
                    (SidePanelComponents.sidePanelListHeaderTitleWithNumberAttributes
                        |> Rs.s_root [ spread ]
                    )
                    { root = { label = label, number = String.fromInt count } }
            , disabled = count == 0
            , content =
                content |> Maybe.map (\c -> div [ css listScroll ] [ c ])
            , onClick = UserToggledSelectionList list
            }
        ]


{-| An open list may shrink to the room the panel has left: the list, the
open tab inside it and the tab's content wrapper are shrinking flex columns
down to `listScroll`, while the tab's title row keeps its height. Only while
open: the closed tab is laid out by the generated component alone.
-}
shrinkWhenOpen : List Css.Style
shrinkWhenOpen =
    [ Css.displayFlex
    , Css.flexDirection Css.column
    , Css.flexShrink (Css.num 1)
    , Css.minHeight Css.zero
    , Css.Global.children
        [ Css.Global.div
            [ Css.flexShrink (Css.num 1)
            , Css.minHeight Css.zero
            , Css.Global.children
                [ Css.Global.div [ Css.flexShrink (Css.num 0) ]
                , Css.Global.selector "div:last-child"
                    [ Css.flexShrink (Css.num 1)
                    , Css.minHeight Css.zero
                    , Css.displayFlex
                    , Css.flexDirection Css.column
                    ]
                ]
            ]
        ]
    ]


{-| The rows of an open list scroll on their own, capped as the tables of
the address details (300px) and shorter when the window has less room; the
column heads stay on top while the rows scroll.
-}
listScroll : List Css.Style
listScroll =
    [ Css.width (Css.pct 100)
    , Css.minHeight Css.zero
    , Css.maxHeight (Css.px 300)
    , Css.overflowY Css.auto
    , Css.paddingBottom (Css.px 8)
    , Css.Global.descendants
        [ Css.Global.selector "thead th"
            [ Css.position Css.sticky |> Css.important
            , Css.top Css.zero |> Css.important
            , Css.zIndex (Css.int 1)
            , Css.property "background-color" Colors.white |> Css.important
            ]
        ]
    ]
