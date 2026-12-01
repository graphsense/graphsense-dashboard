module Msg.Pathfinder.GraphFilter exposing (Msg(..))

import Model.Pathfinder.GraphFilter exposing (Period, StripSlot, TimeMode)


type Msg
    = UserClickedToggleFilter
    | UserClickedCloseFilter
    | UserToggledHideTiny
    | UserClickedChangeLimit
    | UserClickedLimitDone
    | UserChangedLimit Float
    | UserToggledAsset String
    | UserClickedClearAssets
    | UserChangedPeriod (Maybe Period)
    | UserChoseTimeMode TimeMode
      -- date fields, as "2026-03-02"
    | UserChangedDay String
    | UserChangedFrom String
    | UserChangedUntil String
      -- the activity strip: press, drag over and release on its buckets;
      -- a fold carries the buckets on both sides; leaving the strip past
      -- one of its ends carries the bucket at that end; a release anywhere
      -- else ends a drag too
    | UserPressedStripBucket StripSlot
    | UserEnteredStripBucket StripSlot
    | UserEnteredStripFold Period Period
    | UserReleasedStripBucket StripSlot
    | UserLeftStrip (Maybe StripSlot)
    | UserReleasedOffStrip
    | UserToggledShowHidden
    | UserClickedReset
