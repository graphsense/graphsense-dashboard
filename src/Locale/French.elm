module Locale.French exposing (formatDate)

import DateFormat
import Time exposing (Month(..), Posix, Zone)


{-| Like `DateFormat.formatI18n french`, with correct month names. The package
shortens names to three letters, which makes "Jui" of both June and July, and
it capitalises them.
-}
formatDate : String -> Zone -> Posix -> String
formatDate format zone posix =
    let
        month =
            monthName (Time.toMonth zone posix)

        rest part =
            if String.isEmpty part then
                ""

            else
                DateFormat.formatI18n DateFormat.french part zone posix
    in
    format
        |> String.split "MMMM"
        |> List.map (String.split "MMM" >> List.map rest >> String.join month.short)
        |> String.join month.long


monthName : Month -> { long : String, short : String }
monthName month =
    case month of
        Jan ->
            { long = "janvier", short = "janv." }

        Feb ->
            { long = "février", short = "févr." }

        Mar ->
            { long = "mars", short = "mars" }

        Apr ->
            { long = "avril", short = "avr." }

        May ->
            { long = "mai", short = "mai" }

        Jun ->
            { long = "juin", short = "juin" }

        Jul ->
            { long = "juillet", short = "juil." }

        Aug ->
            { long = "août", short = "août" }

        Sep ->
            { long = "septembre", short = "sept." }

        Oct ->
            { long = "octobre", short = "oct." }

        Nov ->
            { long = "novembre", short = "nov." }

        Dec ->
            { long = "décembre", short = "déc." }
