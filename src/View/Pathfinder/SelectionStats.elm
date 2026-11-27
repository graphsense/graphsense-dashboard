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

Each list item can be taken out of the selection, as a Ctrl+click on its node
would. The rows are the generated "Selection stats row"; the blocks, headings
and lists are drawn here until the Figma panel has this layout.

-}

import Config.View as View
import Css
import Css.Pathfinder exposing (sidePanelCss)
import Html.Styled exposing (Html, button, div, span, text)
import Html.Styled.Attributes exposing (css, title)
import Model.Pathfinder as Pathfinder
import Model.Pathfinder.GraphFilter as GraphFilter
import Model.Pathfinder.Id as Id
import Model.Pathfinder.Selection exposing (MultiSelectOptions(..), SelectionList(..))
import Model.Pathfinder.SelectionStats as SelectionStats
import Msg.Pathfinder exposing (Msg(..))
import RecordSetter as Rs
import Theme.Colors as Colors
import Theme.Html.GraphFilters as GraphFilters
import Theme.Html.Icons as Icons
import Theme.Html.SidePanelComponents as SidePanelComponents
import Time
import Util.Css exposing (spread)
import Util.View exposing (onClickWithStop, testId, truncateLongIdentifierWithLengths)
import View.Locale as Locale
import View.Pathfinder.Details exposing (dataTab)


view : View.Config -> Pathfinder.Model -> List MultiSelectOptions -> Html Msg
view vc model selection =
    let
        stats =
            SelectionStats.compute vc.preferredFiatCurrency selection model.network

        money =
            Locale.fiat vc.locale vc.preferredFiatCurrency

        day =
            (*) 1000 >> Time.millisToPosix >> Locale.timestampDateUniform vc.locale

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

        addressItems =
            stats.addressRows
                |> List.map
                    (\r ->
                        listItem vc
                            (MSelectedAddress r.id)
                            [ cell [ Css.flexGrow (Css.num 1) ] (truncateLongIdentifierWithLengths 8 4 (Id.id r.id))
                            , cell [ Css.textAlign Css.right, Css.fontWeight (Css.int 500) ] (r.balance |> Maybe.map money |> Maybe.withDefault "–")
                            ]
                    )

        txItems =
            stats.txRows
                |> List.map
                    (\r ->
                        listItem vc
                            (MSelectedTx r.id)
                            [ cell [ Css.width (Css.px 92) ] (day r.timestamp)
                            , cell [ Css.flexGrow (Css.num 1) ] (truncateLongIdentifierWithLengths 6 3 (Id.id r.id))
                            , cell [ Css.textAlign Css.right, Css.fontWeight (Css.int 500) ] (money r.value)
                            ]
                    )
    in
    div
        [ testId "gs-selection-stats"
        , css
            (SidePanelComponents.sidePanelAddress_details.styles
                ++ sidePanelCss
                ++ [ Css.width (Css.px 360)
                   , Css.marginRight (Css.px 16)
                   , Css.property "box-shadow" ("0 2px 12px " ++ Colors.greyShadow)
                   ]
            )
        ]
        ([ -- the header of the address details, the selection in place of the
           -- address
           div [ css (SidePanelComponents.sidePanelAddressSidePanelAddressHeaderSidePanelAddressHeader_details.styles ++ [ Css.paddingRight (Css.px 16) ]) ]
            [ div [ css SidePanelComponents.sidePanelAddressSidePanelAddressHeaderIconsFrame_details.styles ]
                [ Icons.iconsSelectionTool {} ]
            , div [ css [ Css.flexGrow (Css.num 1), Css.displayFlex, Css.flexDirection Css.column, Css.property "gap" "2px" ] ]
                [ div [ css SidePanelComponents.sidePanelAddressSidePanelAddressHeaderBitcoinAddress_details.styles ]
                    [ text (Locale.interpolated vc.locale "{0} selected" [ String.fromInt (stats.addresses + stats.txs) ]) ]
                , div [ css [ Css.fontSize (Css.px 14), Css.property "color" Colors.greyBlue500 ] ]
                    [ text summary ]
                ]
            , span
                [ testId "gs-selection-stats-close"
                , title (Locale.string vc.locale "Clear selection")
                , css [ Css.cursor Css.pointer, Css.displayFlex, Css.alignSelf Css.flexStart ]
                , onClickWithStop UserClosedDetailsView
                ]
                [ Icons.iconsCloseBlack {} ]
            ]
         , div [ css [ Css.padding3 Css.zero (Css.px 16) (Css.px 16), Css.width (Css.pct 100), Css.boxSizing Css.borderBox ] ]
            ((if stats.addresses > 0 then
                block (Locale.string vc.locale "Addresses")
                    ([ subheading
                        (Locale.string vc.locale "Counts only the transfers shown on the graph")
                        (Locale.string vc.locale "On this graph")
                        (if GraphFilter.isActive model.graphFilter then
                            Just (Locale.string vc.locale "after filters")

                         else
                            Nothing
                        )
                     , statRow (Locale.string vc.locale "Into the selection") (money stats.inflow) (Locale.string vc.locale "From addresses that are not selected")
                     , statRow (Locale.string vc.locale "Out of the selection") (money stats.outflow) (Locale.string vc.locale "To addresses that are not selected")
                     , statRow (Locale.string vc.locale "Within the selection") (money stats.between) (Locale.string vc.locale "Between the selected addresses")
                     ]
                        ++ (case stats.txsBetween of
                                Just n ->
                                    [ statRow (Locale.string vc.locale "Transactions between the two") (String.fromInt n) "" ]

                                Nothing ->
                                    []
                           )
                        ++ [ subheading
                                (Locale.string vc.locale "Every transfer of these addresses, also those not on the graph")
                                (Locale.string vc.locale "Full history")
                                Nothing
                           , statRow (Locale.string vc.locale "Received") (money stats.received) ""
                           , statRow (Locale.string vc.locale "Sent") (money stats.sent) ""
                           , statRow (Locale.string vc.locale "Balance now") (money stats.balance) ""
                           , statRow (Locale.string vc.locale "Active") (period stats.firstActivity stats.lastActivity) ""
                           ]
                    )

              else
                []
             )
                ++ (if stats.txs > 0 then
                        block (Locale.string vc.locale "Transactions")
                            [ statRow (Locale.string vc.locale "Total value") (money stats.txValue) ""
                            , statRow (Locale.string vc.locale "When") (period stats.txFirst stats.txLast) ""
                            ]

                    else
                        []
                   )
            )
         ]
            -- the lists at the bottom, as the transactions of an address
            ++ (if stats.addresses > 0 then
                    [ listTab "gs-selection-list-addresses"
                        (Locale.string vc.locale "Selected addresses")
                        stats.addresses
                        SelectedAddressesList
                        (if isOpen SelectedAddressesList then
                            Just (listBox [ Locale.string vc.locale "Address", Locale.string vc.locale "Balance" ] addressItems)

                         else
                            Nothing
                        )
                    ]

                else
                    []
               )
            ++ (if stats.txs > 0 then
                    [ listTab "gs-selection-list-txs"
                        (Locale.string vc.locale "Selected transactions")
                        stats.txs
                        SelectedTxsList
                        (if isOpen SelectedTxsList then
                            Just (listBox [ Locale.string vc.locale "Timestamp", Locale.string vc.locale "Tx hash", Locale.string vc.locale "Value" ] txItems)

                         else
                            Nothing
                        )
                    ]

                else
                    []
               )
        )


block : String -> List (Html Msg) -> List (Html Msg)
block title content =
    [ div [ css [ Css.marginTop (Css.px 16), Css.paddingTop (Css.px 12), Css.borderTop3 (Css.px 1) Css.solid Css.transparent, Css.property "border-top-color" Colors.greyBlue50 ] ]
        (div [ css [ Css.fontSize (Css.px 14), Css.fontWeight (Css.int 600), Css.marginBottom (Css.px 4) ] ] [ text title ]
            :: content
        )
    ]


subheading : String -> String -> Maybe String -> Html Msg
subheading tooltip label note =
    div
        [ title tooltip
        , css
            [ Css.fontSize (Css.px 11)
            , Css.fontWeight (Css.int 600)
            , Css.property "color" Colors.greyBlue500
            , Css.marginTop (Css.px 8)
            , Css.marginBottom (Css.px 2)
            , Css.displayFlex
            , Css.property "gap" "6px"
            ]
        ]
        [ text label
        , note |> Maybe.map (\n -> span [ css [ Css.fontWeight (Css.int 400) ] ] [ text n ]) |> Maybe.withDefault (text "")
        ]


statRow : String -> String -> String -> Html Msg
statRow label value tooltip =
    GraphFilters.selectionStatsRowWithAttributes
        (GraphFilters.selectionStatsRowAttributes
            |> Rs.s_root
                ((if String.isEmpty tooltip then
                    []

                  else
                    [ title tooltip ]
                 )
                    ++ [ css [ Css.width (Css.pct 100) |> Css.important ] ]
                )
        )
        { root = { label = label, value = value } }


{-| A list of the selection as a section of the details panels (as the
transactions of an address): a title row with the count, the list below it
while open.
-}
listTab : String -> String -> Int -> SelectionList -> Maybe (Html Msg) -> Html Msg
listTab tid label count list content =
    div [ testId tid, css [ Css.width (Css.pct 100) ] ]
        [ dataTab
            { title =
                SidePanelComponents.sidePanelListHeaderTitleWithNumberWithAttributes
                    (SidePanelComponents.sidePanelListHeaderTitleWithNumberAttributes
                        |> Rs.s_root [ spread ]
                    )
                    { root = { label = label, number = String.fromInt count } }
            , disabled = count == 0
            , content = content |> Maybe.map (\c -> div [ css [ Css.padding3 Css.zero (Css.px 16) (Css.px 12) ] ] [ c ])
            , onClick = UserToggledSelectionList list
            }
        ]


{-| The list with column headings styled as the transaction tables' of the
details panels (generated list head cell).
-}
listBox : List String -> List (Html Msg) -> Html Msg
listBox headings items =
    let
        headStyles =
            SidePanelComponents.sidePanelListHeadCell_details.styles
                ++ SidePanelComponents.sidePanelListHeadCellPlaceholder_details.styles
    in
    div [ css [ Css.marginTop (Css.px 4), Css.fontSize (Css.px 12) ] ]
        (div
            [ css
                [ Css.displayFlex
                , Css.property "gap" "8px"
                , Css.paddingLeft (Css.px 4)
                , Css.paddingRight (Css.px 34)
                ]
            ]
            (List.indexedMap
                (\i h ->
                    span
                        [ css
                            (headStyles
                                ++ (if i == List.length headings - 1 then
                                        [ Css.flexGrow (Css.num 1)
                                        , Css.justifyContent Css.flexEnd |> Css.important
                                        , Css.paddingRight Css.zero |> Css.important
                                        ]

                                    else if i == 0 && List.length headings > 2 then
                                        [ Css.width (Css.px 92), Css.flexShrink Css.zero ]

                                    else
                                        [ Css.flexGrow (Css.num 1) ]
                                   )
                            )
                        ]
                        [ text h ]
                )
                headings
            )
            :: items
        )


listItem : View.Config -> MultiSelectOptions -> List (Html Msg) -> Html Msg
listItem vc item cells =
    div
        [ testId "gs-selection-list-item"
        , css
            [ Css.displayFlex
            , Css.alignItems Css.center
            , Css.property "gap" "8px"
            , Css.padding2 (Css.px 5) (Css.px 4)
            , Css.borderRadius (Css.px 4)
            , Css.hover [ Css.property "background-color" Colors.greyBlue20 ]
            ]
        ]
        (cells
            ++ [ button
                    [ testId "gs-selection-list-remove"
                    , title (Locale.string vc.locale "Remove from selection")
                    , onClickWithStop (UserClickedRemoveFromSelection item)
                    , css
                        [ Css.width (Css.px 22)
                        , Css.height (Css.px 22)
                        , Css.flexShrink Css.zero
                        , Css.border Css.zero
                        , Css.borderRadius (Css.px 11)
                        , Css.property "background-color" "transparent"
                        , Css.property "color" Colors.greyBlue500
                        , Css.fontSize (Css.px 16)
                        , Css.lineHeight (Css.px 22)
                        , Css.cursor Css.pointer
                        , Css.hover [ Css.property "background-color" Colors.greyBlue50, Css.property "color" Colors.greyBlue900 ]
                        ]
                    ]
                    [ text "−" ]
               ]
        )


cell : List Css.Style -> String -> Html Msg
cell styles content =
    span [ css (Css.whiteSpace Css.noWrap :: Css.overflow Css.hidden :: Css.textOverflow Css.ellipsis :: Css.minWidth Css.zero :: styles) ] [ text content ]
