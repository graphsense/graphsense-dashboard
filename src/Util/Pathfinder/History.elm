module Util.Pathfinder.History exposing (shallPushHistory)

import Model.Pathfinder exposing (Model)
import Msg.Pathfinder exposing (Msg(..))
import Msg.Pathfinder.AddressDetails as AddressDetails
import Msg.Pathfinder.RelationDetails as RelationDetails
import Plugin.Update as Plugin


shallPushHistory : Msg -> Model -> Bool
shallPushHistory msg _ =
    case msg of
        InternalConversionLoopAddressesLoaded _ _ ->
            False

        InternalExpandSpecificTxAndAddress _ _ _ _ ->
            False

        EventualMessagesHeartBeat ->
            False

        UserClickedGraph _ ->
            False

        SearchMsg _ ->
            False

        UserPushesLeftMouseButtonOnGraph _ ->
            False

        UserPushesRightMouseButtonOnGraph _ ->
            False

        UserMovesMouseOnGraph _ ->
            False

        UserWheeledOnGraph _ _ _ ->
            False

        PluginMsg pmsg ->
            Plugin.shallPushHistory pmsg

        UserPushesLeftMouseButtonOnAddress _ _ ->
            False

        UserReleasesMouseButton ->
            False

        UserToggleAnnotationSettings ->
            False

        UserOpensAddressAnnotationDialog _ ->
            False

        UserOpensTxAnnotationDialog _ ->
            False

        UserClickedRestart ->
            False

        UserClickedRestartYes ->
            True

        UserClickedUndo ->
            False

        UserClickedRedo ->
            False

        UserClosedDetailsView ->
            False

        UserToggledSelectionList _ ->
            False

        UserSortedSelectedTxs _ ->
            False

        UserPressedModKey ->
            False

        UserReleasedModKey ->
            False

        UserPressedShiftKey ->
            False

        UserReleasedShiftKey ->
            False

        RuntimeModKeyHeld _ ->
            False

        RuntimeModKeyHeldBriefly _ ->
            False

        UserReleasedEscape ->
            False

        UserPressedFocusKey ->
            False

        UserClickedFocus ->
            False

        UserClickedToolbarFocus ->
            False

        UserClickedExitFocus ->
            False

        UserClickedClearAll ->
            False

        UserToggledFocusAfterArrival ->
            False

        UserPressedHotkey _ ->
            False

        UserPressedArrowKey _ ->
            False

        UserPressedArrowKeyUp ->
            False

        UserPressedArrowKeyDown ->
            False

        UserClickedShowLegend ->
            False

        UserClickedShowShortcuts ->
            False

        UserClickedToggleHelpDropdown ->
            False

        AddressDetailsMsg _ am ->
            case am of
                AddressDetails.RelatedAddressesVisibleTableSelectBoxMsg _ ->
                    False

                AddressDetails.RelatedAddressesPubkeyTablePagedTableMsg _ ->
                    False

                AddressDetails.BrowserGotPubkeyRelations _ ->
                    False

                AddressDetails.UserClickedTxCheckboxInTable _ ->
                    True

                AddressDetails.UserClickedAllTxCheckboxInTable ->
                    True

                AddressDetails.UserClickedToggleNeighborsTable _ ->
                    False

                AddressDetails.UserClickedToggleTransactionTable ->
                    False

                AddressDetails.UserClickedContinueChangeTracing ->
                    False

                AddressDetails.UserClickedActor _ ->
                    False

                AddressDetails.UserClickedToggleBalanceDetails ->
                    False

                AddressDetails.UserClickedToggleTotalReceivedDetails ->
                    False

                AddressDetails.UserClickedToggleTotalSpentDetails ->
                    False

                AddressDetails.UserClickedToggleClusterDetailsOpen ->
                    False

                AddressDetails.UserClickedShowPubkeyRelatedAddresses ->
                    False

                AddressDetails.TransactionsTableSubTableMsg _ ->
                    False

                AddressDetails.NeighborsTableSubTableMsg _ _ ->
                    False

                AddressDetails.GotTxsForAddressDetails _ _ ->
                    False

                AddressDetails.GotNeighborsForAddressDetails _ _ _ ->
                    False

                AddressDetails.TransactionFilterMsg _ ->
                    False

                AddressDetails.TableMsg _ ->
                    False

                AddressDetails.RelatedAddressesTableMsg _ ->
                    False

                AddressDetails.RelatedAddressesPubkeyTableMsg _ ->
                    False

                AddressDetails.BrowserGotEntityAddressesForRelatedAddressesTable _ ->
                    False

                AddressDetails.BrowserGotEntityAddressTagsForRelatedAddressesTable _ _ ->
                    False

                AddressDetails.UserClickedToggleRelatedAddressesTable ->
                    False

                AddressDetails.RelatedAddressesTableSubTableMsg _ ->
                    False

                AddressDetails.UserClickedAddressCheckboxInTable _ ->
                    True

                AddressDetails.UserClickedAggEdgeCheckboxInTable _ _ _ ->
                    True

                AddressDetails.NoOp ->
                    False

                AddressDetails.UserClickedTx _ ->
                    False

                AddressDetails.BrowserGotAddressesForTags _ _ ->
                    False

                AddressDetails.TooltipMsg _ ->
                    False

                AddressDetails.ExportCSVMsg _ _ ->
                    False

                AddressDetails.GotAddressTxsForExport _ _ ->
                    False

                AddressDetails.BrowserGotBulkTxsForExport _ _ _ _ _ _ ->
                    False

                AddressDetails.BrowserGotBulkTagsForExport _ _ _ _ ->
                    False

                AddressDetails.WorkflowNextUtxoTx _ _ ->
                    False

        TxDetailsMsg _ ->
            False

        RelationDetailsMsg _ ms ->
            case ms of
                RelationDetails.UserClickedAllTxCheckboxInTable _ ->
                    True

                RelationDetails.UserClickedTxCheckboxInTable _ ->
                    True

                RelationDetails.UserClickedToggleTable _ ->
                    False

                RelationDetails.TableMsg _ _ ->
                    False

                RelationDetails.BrowserGotLinks _ _ _ ->
                    False

                RelationDetails.BrowserGotLinksForExport _ _ _ ->
                    False

                RelationDetails.UserClickedTx _ ->
                    False

                RelationDetails.NoOp ->
                    False

                RelationDetails.TransactionFilterMsg _ _ ->
                    False

                RelationDetails.ExportCSVMsg _ _ _ ->
                    False

                RelationDetails.TooltipMsg _ ->
                    False

        AnimationFrameDeltaForTransform _ ->
            False

        AnimationFrameDeltaForMove _ ->
            False

        BrowserGotAddressDataToRefresh _ ->
            False

        BrowserGotAddressData _ _ ->
            False

        BrowserGotAddressPubkeyRelations _ _ ->
            False

        BrowserGotClusterData _ _ ->
            False

        BrowserGotAddressesTags _ _ ->
            False

        BrowserGotTagSummary _ _ _ ->
            False

        BrowserGotClusterTagsProbe _ _ ->
            False

        UserClickedAddressExpandHandle _ _ ->
            True

        UserClickedAddressExpandHandleInIoTable _ _ _ _ ->
            True

        UserClickedAddress _ ->
            False

        UserClickedCrosschainAddress _ ->
            True

        NoOp ->
            False

        UserPressedSearchHotkey ->
            False

        OnGraphSearchMsg _ ->
            False

        -- view state: filters are not part of undo/redo
        GraphFilterMsg _ ->
            False

        -- moves the view only
        OverviewMsg _ ->
            False

        BrowserGotActor _ _ ->
            False

        UserClickedActor _ ->
            False

        BrowserGotActorForDialog _ _ ->
            False

        BrowserGotTx _ _ ->
            False

        BrowserGotRouteTx _ _ _ _ _ ->
            False

        BrowserGotTxFlow _ _ _ ->
            False

        BrowserGotConversionLoop _ _ _ _ ->
            False

        BrowserGotConversionInputLeg _ _ _ _ ->
            False

        BrowserGotConversions _ _ _ ->
            False

        ChangedDisplaySettingsMsg _ ->
            False

        UserClickedTx _ ->
            False

        UserClickedAddressCheckboxInTable _ ->
            True

        UserClickedAllAddressCheckboxInTable _ ->
            True

        WorkflowNextUtxoTx _ _ _ ->
            False

        WorkflowNextTxByTime _ _ _ ->
            False

        WorkflowNextUtxoTxPrefetch _ _ ->
            False

        WorkflowNextTxByTimePrefetch _ _ ->
            False

        BrowserGotPrefetchedAddressData _ _ ->
            False

        UserPushesLeftMouseButtonOnUtxoTx _ _ ->
            False

        UserClickedRemoveAddressFromGraph _ ->
            True

        UserReleasedDeleteKey ->
            True

        UserMovesMouseOverTx _ ->
            False

        UserMovesMouseOutTx _ ->
            False

        UserMovesMouseOverAggEdge _ ->
            False

        UserMovesMouseOutConversionEdge _ _ ->
            False

        UserMovesMouseOverConversionEdge _ _ ->
            False

        UserMovesMouseOutAggEdge _ ->
            False

        UserMovesMouseOverAddress _ ->
            False

        UserMovesMouseOutAddress _ ->
            False

        UserInputsAnnotation _ _ ->
            True

        UserSelectsAnnotationColor _ _ ->
            True

        UserPushesLeftMouseButtonOnAggEdgeLabel _ _ _ ->
            False

        UserPushesLeftMouseButtonOnConversionNode _ _ ->
            False

        ToolbarHovercardMsg _ ->
            False

        UserClickedExportGraph _ ->
            False

        BrowserGotTagSummariesForExportGraphTxsAsCSV _ _ _ _ ->
            False

        UserClickedToolbarDeleteIcon ->
            True

        UserClickedContextMenuDeleteIcon _ ->
            True

        UserClickedFitGraph ->
            False

        UserClickedSelectionTool ->
            False

        UserClickedSaveGraph _ ->
            False

        UserClickedOpenGraph ->
            False

        BrowserGotBulkAddresses _ ->
            False

        BrowserGotBulkTxs _ _ ->
            False

        UserOpensContextMenu _ _ ->
            False

        UserClosesContextMenu ->
            False

        UserClickedContextMenuOpenInNewTab _ ->
            False

        UserClickedContextMenuIdToClipboard _ ->
            False

        RuntimePostponedUpdateByRoute _ ->
            False

        BrowserWaitedAfterReleasingMouseButton ->
            False

        UserOpensDialogWindow _ ->
            False

        UserGotDataForTagsListDialog _ _ ->
            False

        UserGotMoreAddressTagsForDialog _ _ ->
            False

        UserGotClusterTagsForDialog _ _ ->
            False

        UserGotMoreClusterTagsForDialog _ _ ->
            False

        BrowserGotTagSummaries _ _ ->
            False

        UserClickedToggleTracingMode ->
            False

        BrowserGotRelationsToVisibleNeighbors _ _ ->
            False

        InternalPathfinderAddedAddress _ ->
            False

        UserClickedAggEdge _ ->
            False

        UserClickedConversionEdge _ _ ->
            False

        ConversionDetailsMsg _ _ ->
            False

        UserClickedContextMenuAlignHorizontally ->
            True

        InternalExportGraphTxsCompleted ->
            False

        BrowserGotGraphML _ _ ->
            False

        InternalChangedTxFilter _ _ ->
            False

        InternalHoveredQuickFilter _ ->
            False

        TransactionFilterMsg _ ->
            False

        TooltipMsg _ ->
            False

        RepositionTooltip ->
            False
