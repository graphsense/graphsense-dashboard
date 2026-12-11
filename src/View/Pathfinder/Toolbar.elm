module View.Pathfinder.Toolbar exposing (Config, view)

import Config.View as View
import Css
import Html.Styled exposing (Html, div)
import Html.Styled.Attributes as HA exposing (css, id)
import Model.Pathfinder.Tools exposing (PointerTool(..), ToolbarHovercardType(..), toolbarHovercardTypeToId)
import Msg.Pathfinder exposing (DisplaySettingsMsg(..), Msg(..))
import RecordSetter as Rs
import Theme.Colors
import Theme.Html.Icons as Icons
import Theme.Html.SettingsComponents as SettingsComponents
import Util.Pathfinder.Shortcuts as Shortcuts
import Util.View exposing (onClickWithStop, testId)
import Util.View.Loadingspinner as Loadingspinner
import View.Locale as Locale
import View.Pathfinder.GraphFilter as GraphFilterView


type alias Config =
    { undoDisabled : Bool
    , redoDisabled : Bool
    , deleteDisabled : Bool
    , newDisabled : Bool
    , annotateDisabled : Bool

    -- nothing selected and focus off
    , focusDisabled : Bool
    , focusActive : Bool
    , pointerTool : PointerTool
    , exportName : String
    , alignHorizontalDisabled : Bool
    , export : Bool
    , activeFilters : Int
    , filterOpen : Bool
    }


view : View.Config -> Config -> Html Msg
view vc config =
    let
        iconsAttr tid titl disabled msg =
            iconsAttrWithHint tid titl Nothing disabled msg

        -- the tooltip carries the shortcut, e.g. "Save file (Ctrl+S)"
        iconsAttrWithHint tid titl shortcut disabled msg =
            [ testId tid
            , css
                [ Css.cursor Css.pointer
                , Css.property "pointer-events" "bounding-box"
                ]
            , Locale.string vc.locale titl
                ++ (shortcut
                        |> Maybe.map (Shortcuts.chord vc.isMac >> (\c -> " (" ++ c ++ ")"))
                        |> Maybe.withDefault ""
                   )
                |> HA.title
            ]
                ++ (if disabled then
                        [ css [ Css.opacity <| Css.num 0.3 ] ]

                    else
                        [ onClickWithStop msg ]
                   )

        highlightBackground pointer =
            highlightBackgroundWhen (config.pointerTool == pointer)

        highlightBackgroundWhen on =
            [ Css.important <|
                Css.property "background-color" <|
                    if on then
                        Theme.Colors.toolbarHighlight

                    else
                        "transparent"
            , Css.borderRadius (Css.px 5)
            ]
    in
    SettingsComponents.toolbarWithInstances
        (SettingsComponents.toolbarAttributes
            |> Rs.s_iconsNewFile
                (iconsAttr "gs-toolbar-new" "Restart" config.newDisabled UserClickedRestart)
            |> Rs.s_iconsSelectionTool
                (css (highlightBackground Select)
                    :: iconsAttr "gs-toolbar-select" "selection Tool" False UserClickedSelectionTool
                )
            |> Rs.s_iconsCenterGraph
                (iconsAttr "gs-toolbar-center" "center graph" False UserClickedFitGraph)
            |> Rs.s_iconsSave
                (iconsAttrWithHint "gs-toolbar-save" "save file" (Just Shortcuts.save) False (UserClickedSaveGraph Nothing))
            |> Rs.s_iconsExport
                (iconsAttrWithHint "gs-toolbar-export" "export graph" (Just Shortcuts.export) False (UserClickedExportGraph Nothing))
            |> Rs.s_iconsOpen
                (iconsAttrWithHint "gs-toolbar-open" "open" (Just Shortcuts.open) False UserClickedOpenGraph)
            |> Rs.s_iconsHorizontalAlign
                (iconsAttr "gs-toolbar-align-horizontal" "align horizontally" config.alignHorizontalDisabled UserClickedContextMenuAlignHorizontally)
        )
        (let
            ls =
                Loadingspinner.html
                    [ css
                        [ Css.width <| Css.px 22
                        , Css.position Css.absolute
                        , Css.top (Css.px 1)
                        , Css.left (Css.px 1)
                        ]
                    ]
                    |> List.singleton
                    |> div
                        [ css
                            [ Css.width (Css.px 24)
                            , Css.height (Css.px 24)
                            , Css.position Css.relative
                            ]
                        ]
         in
         SettingsComponents.toolbarInstances
            -- Figma draws Delete before Annotate; the design (review
            -- 2026-12-11) has Annotate first, so the two slots swap their
            -- content until the toolbar in Figma is reordered
            |> Rs.s_iconsDelete
                (Just
                    (Icons.iconsAnnotateWithAttributes
                        (Icons.iconsAnnotateAttributes
                            |> Rs.s_root
                                (id (toolbarHovercardTypeToId Annotation)
                                    :: iconsAttr "gs-toolbar-annotate" "Annotate" config.annotateDisabled UserToggleAnnotationSettings
                                )
                            |> Rs.s_highlight [ css [ Css.property "fill" Theme.Colors.greyBlue500 |> Css.important ] ]
                        )
                        {}
                    )
                )
            |> Rs.s_iconsAnnotate
                (Just
                    (Icons.iconsDeleteWithAttributes
                        (Icons.iconsDeleteAttributes
                            |> Rs.s_root
                                (iconsAttrWithHint "gs-toolbar-delete" "Delete" (Just Shortcuts.deleteSelection) config.deleteDisabled UserClickedToolbarDeleteIcon)
                            |> Rs.s_trash [ css [ Css.property "fill" Theme.Colors.greyBlue500 |> Css.important ] ]
                        )
                        {}
                    )
                )
            -- Focus sits right of the filter button (design review
            -- 2026-12-11), hand-placed until the toolbar in Figma has a
            -- slot for it
            |> Rs.s_graphFilter
                (Just
                    (div [ css [ Css.displayFlex, Css.alignItems Css.center, Css.property "gap" "2px" ] ]
                        [ GraphFilterView.toolbarButton vc { activeFilters = config.activeFilters, open = config.filterOpen }
                        , div
                            (css (highlightBackgroundWhen config.focusActive)
                                :: iconsAttrWithHint "gs-toolbar-focus" "Focus" (Just Shortcuts.focus) config.focusDisabled UserClickedToolbarFocus
                            )
                            [ Icons.iconsFocusWithAttributes
                                (Icons.iconsFocusAttributes
                                    |> Rs.s_corners [ css [ Css.property "fill" Theme.Colors.greyBlue500 |> Css.important ] ]
                                    |> Rs.s_center [ css [ Css.property "fill" Theme.Colors.greyBlue500 |> Css.important ] ]
                                )
                                {}
                            ]
                        ]
                    )
                )
            |> Rs.s_iconsDisplayConfiguration
                (Just
                    (Icons.iconsDisplayConfigurationWithAttributes
                        (Icons.iconsDisplayConfigurationAttributes
                            |> Rs.s_root
                                (id (toolbarHovercardTypeToId Settings)
                                    :: iconsAttr "gs-toolbar-display-settings" "Display settings" False (ChangedDisplaySettingsMsg UserClickedToggleDisplaySettings)
                                )
                            -- the icon's own fill is the sidebar's near
                            -- black; the toolbar draws its icons grey
                            |> Rs.s_combinedShape [ css [ Css.property "fill" Theme.Colors.greyBlue500 |> Css.important ] ]
                        )
                        {}
                    )
                )
            |> Rs.s_iconsExport
                (if config.export then
                    Just ls

                 else
                    Nothing
                )
        )
        -- Figma draws the iconsRedo slot first: the two slots swap their
        -- content so Undo comes before Redo (design review 2026-12-11)
        { iconsUndo =
            { variant =
                Icons.iconsRedoWithAttributes
                    (Icons.iconsRedoAttributes
                        |> Rs.s_root
                            (iconsAttrWithHint "gs-toolbar-redo" "Redo" (Just Shortcuts.redo) config.redoDisabled UserClickedRedo)
                    )
                    { root = { state = Icons.IconsRedoStateActive } }
            }
        , iconsRedo =
            { variant =
                Icons.iconsUndoWithAttributes
                    (Icons.iconsUndoAttributes
                        |> Rs.s_root
                            (iconsAttrWithHint "gs-toolbar-undo" "Undo" (Just Shortcuts.undo) config.undoDisabled UserClickedUndo)
                    )
                    { root = { state = Icons.IconsUndoStateActive } }
            }

        -- the filter button comes whole through the graphFilter slot; these
        -- only feed the generated default, which is never drawn
        , countBadge = { count = String.fromInt config.activeFilters }
        , graphFilter = { badgeVisible = config.activeFilters > 0 }
        , root = { highlightVisible = False, graphFilterVisible = True }
        }
