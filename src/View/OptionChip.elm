module View.OptionChip exposing (view)

{-| A toggle chip from the generated "Graph filters" frame: the asset chips of
the on-graph filter and of the side-panel transaction filter, and the time
mode chips.

@docs view

-}

import Css
import Html.Styled exposing (Html)
import Html.Styled.Attributes as HA exposing (css)
import Theme.Html.GraphFilters as GraphFilters
import Util.View exposing (onClickWithStop, testId, testKey)


{-| `view id label selected onClick`: `id` is the element's test id, `label`
also its test key.
-}
view : String -> String -> Bool -> msg -> Html msg
view id label selected onClick =
    GraphFilters.optionChipWithAttributes
        { option = []
        , root =
            [ testId id
            , testKey label
            , HA.attribute "aria-pressed"
                (if selected then
                    "true"

                 else
                    "false"
                )
            , onClickWithStop onClick
            , css [ Css.cursor Css.pointer ]
            ]
        }
        { root =
            { selected =
                if selected then
                    GraphFilters.OptionChipSelectedTrue

                else
                    GraphFilters.OptionChipSelectedFalse
            , option = label
            }
        }
