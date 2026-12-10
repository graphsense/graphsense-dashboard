module Util.Pathfinder.Shortcuts exposing
    ( Shortcut
    , all
    , chord
    , deleteSelection
    , export
    , focus
    , hintDelayMs
    , modKeyLabel
    , modSelectingDelayMs
    , open
    , redo
    , save
    , undo
    )

{-| The Pathfinder's keyboard shortcuts, in one place, so the toolbar tooltips
and the shortcut hint overlay cannot drift apart from each other or from the
handlers in `Sub.Pathfinder` and `main.js`.

`label` is a translation key.

-}


type alias Shortcut =
    { keys : List String
    , withMod : Bool
    , label : String
    }


{-| How long Ctrl/Cmd has to be held before the hint overlay shows. Long enough
that an ordinary chord (Ctrl+S) or a Ctrl+click never sees it.
-}
hintDelayMs : Float
hintDelayMs =
    600


{-| How long Ctrl/Cmd has to be held before the toolbar shows the selection tool
as active. Just long enough that an ordinary chord (Ctrl+S) does not flash it.
-}
modSelectingDelayMs : Float
modSelectingDelayMs =
    200


addAddress : Shortcut
addAddress =
    Shortcut [ "K" ] True "Add address or tx"


findOnGraph : Shortcut
findOnGraph =
    Shortcut [ "F" ] True "Find on graph"


save : Shortcut
save =
    Shortcut [ "S" ] True "save file"


open : Shortcut
open =
    Shortcut [ "O" ] True "open"


export : Shortcut
export =
    Shortcut [ "E" ] True "export graph"


duplicate : Shortcut
duplicate =
    Shortcut [ "D" ] True "Duplicate graph in new tab"


undo : Shortcut
undo =
    Shortcut [ "Z" ] True "Undo"


redo : Shortcut
redo =
    Shortcut [ "Y" ] True "Redo"


selectAll : Shortcut
selectAll =
    Shortcut [ "A" ] True "Select all"


{-| A pointer gesture, not a key: the overlay's row reads "Ctrl Click for
multi-select", and it has no chord of its own.
-}
multiSelect : Shortcut
multiSelect =
    Shortcut [] True "Click for multi-select"


deleteSelection : Shortcut
deleteSelection =
    Shortcut [ "Del" ] False "Delete selection"


navigate : Shortcut
navigate =
    Shortcut [ "←", "→", "↑", "↓" ] False "Move the selection along the graph"


focus : Shortcut
focus =
    Shortcut [ "F" ] False "Focus on the selection"


escape : Shortcut
escape =
    Shortcut [ "Esc" ] False "Close search or dialog"


{-| In the order the overlay lists them.
-}
all : List Shortcut
all =
    [ addAddress
    , findOnGraph
    , save
    , open
    , export
    , duplicate
    , undo
    , redo
    , selectAll
    , multiSelect
    , deleteSelection
    , focus
    , navigate
    , escape
    ]


modKeyLabel : Bool -> String
modKeyLabel isMac =
    if isMac then
        "⌘"

    else
        "Ctrl"


{-| The chord as a tooltip writes it: `Ctrl+S`, or `⌘S` on macOS.
-}
chord : Bool -> Shortcut -> String
chord isMac shortcut =
    let
        keys =
            String.join " " shortcut.keys
    in
    if not shortcut.withMod then
        keys

    else if isMac then
        modKeyLabel isMac ++ keys

    else
        modKeyLabel isMac ++ "+" ++ keys
