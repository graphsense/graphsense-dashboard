module Msg.Pathfinder.GraphFilter exposing (Msg(..))

import Model.Pathfinder.GraphFilter exposing (Period, StripGeometry, StripPoint, TimeMode)


type Msg
    = UserClickedToggleFilter
    | UserClickedCloseFilter
    | UserToggledHideTiny
    | UserClickedChangeLimit
    | UserClickedLimitDone
    | UserChangedLimit Float
    | UserToggledAsset String
      -- the last shown asset chip: it stays on
    | UserClickedLastAsset
    | UserClickedClearAssets
    | UserChangedPeriod (Maybe Period)
    | UserChoseTimeMode TimeMode
      -- date fields, as "2026-03-02"
    | UserChangedDay String
    | UserChangedFrom String
    | UserChangedUntil String
      -- the activity strip: a press (with the strip's bars), the pointer
      -- on a half slot or fold, leaving the strip (past one of its ends:
      -- that end), and the release, anywhere
    | UserPressedStrip (List Period) StripGeometry StripPoint
      -- a press on a blue end line of the picked range: the other end
      -- stays where it is, this one follows the drag
    | UserGrabbedStripEdge (List Period) StripGeometry StripPoint
      -- the pointer moved while a strip drag is on (page x)
    | UserMovedStripPointer Float
    | UserEnteredStrip StripPoint
    | UserLeftStrip (Maybe StripPoint)
    | UserReleasedStrip
    | UserToggledShowHidden
    | UserClickedReset
