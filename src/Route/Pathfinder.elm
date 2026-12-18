module Route.Pathfinder exposing (AddressHopType(..), Config, PathHopType(..), Route(..), Thing(..), addressRoute, addressRouteWithFilter, aggEdgeRoute, parser, pathRoute, toUrl, txRoute)

import Iso8601
import List.Extra
import Model.DateFilter as DateFilter exposing (DateFilterRaw)
import Plugin.Model
import Url
import Url.Builder exposing (QueryParameter, absolute, string)
import Util.Url.Parser as P exposing (Parser, map, oneOf, s)
import Util.Url.Parser.Query as Q


type alias Config =
    { networks : List String
    }


type Route
    = Root
    | Actor String
    | Label String
    | Network String Thing
    | Path String (List PathHopType)
    | Plugin ( Plugin.Model.PluginType, String )


type PathHopType
    = AddressHop AddressHopType String
    | TxHop String


type AddressHopType
    = SourceAddress
    | DestinationAddress
    | NormalAddress


hopToString : PathHopType -> String
hopToString h =
    case h of
        AddressHop SourceAddress a ->
            "SA_" ++ a

        AddressHop DestinationAddress a ->
            "DA_" ++ a

        AddressHop NormalAddress a ->
            "HA_" ++ a

        TxHop t ->
            "T_" ++ t


stringToHop : String -> Maybe PathHopType
stringToHop s =
    -- VA_ and PA_ are the former names of SA_ and DA_: shared links use them
    if String.startsWith "SA_" s || String.startsWith "VA_" s then
        Just (AddressHop SourceAddress (String.dropLeft 3 s))

    else if String.startsWith "DA_" s || String.startsWith "PA_" s then
        Just (AddressHop DestinationAddress (String.dropLeft 3 s))

    else if String.startsWith "HA_" s then
        Just (AddressHop NormalAddress (String.dropLeft 3 s))

    else if String.startsWith "T_" s then
        Just (TxHop (String.dropLeft 2 s))

    else
        Nothing


type Thing
    = Address String (Maybe DateFilterRaw)
    | Tx String
    | Block Int
    | Relation String String


toUrl : Route -> String
toUrl r =
    case r of
        Root ->
            absolute [] []

        -- Actor ids and tag labels are free text: a label like "Foo / Bar"
        -- would otherwise widen the path by a segment and lose the route
        -- entirely, and a "?" would truncate it. Neither Url.Builder nor
        -- Util.Url.Parser touches percent encoding on its own, so both ends
        -- do it here (see freeText).
        Actor s ->
            absolute [ "actor", Url.percentEncode s ] []

        Label s ->
            absolute [ "label", Url.percentEncode s ] []

        Network c si ->
            let
                ( itemPath, itemQuery ) =
                    thingToUrl si
            in
            absolute (c :: itemPath) itemQuery

        Path net steps ->
            absolute
                [ net
                , pathSegment
                , String.join pathSeparator (steps |> List.map hopToString)
                ]
                []

        Plugin ( ns, p ) ->
            "/" ++ Plugin.Model.pluginTypeToNamespace ns ++ "/" ++ p


thingToUrl : Thing -> ( List String, List QueryParameter )
thingToUrl t =
    case t of
        Address a Nothing ->
            ( [ "address", a ], [] )

        Address a (Just dateFilter) ->
            ( [ "address", a, "transactions" ]
            , [ dateFilter.fromDate |> Maybe.map (Iso8601.fromTime >> string "from")
              , dateFilter.toDate |> Maybe.map (Iso8601.fromTime >> string "to")
              ]
                |> List.filterMap identity
            )

        Tx h ->
            ( [ "tx", h ], [] )

        Block nr ->
            ( [ "block", String.fromInt nr ], [] )

        Relation a b ->
            ( [ "relation", a, b ], [] )


parser : Config -> Parser (Route -> a) a
parser c =
    oneOf
        [ map Network (parseCurrency c |> P.slash thing)
        , map Path (parseCurrency c |> P.slash (P.s pathSegment) |> P.slash parsePath)
        , map Label (P.s "label" |> P.slash freeText)
        , map Actor (P.s "actor" |> P.slash freeText)
        , map Root P.top
        ]


{-| A path segment holding free text, percent-decoded — the counterpart of the
`Url.percentEncode` in `toUrl`. `P.string` hands the segment back raw, which is
right for identifiers that are URL-safe by construction (addresses, hashes) and
wrong for anything a user or a tagpack can write.
-}
freeText : Parser (String -> a) a
freeText =
    P.custom "FREETEXT" Url.percentDecode


addressSegment : String
addressSegment =
    "address"


blockSegment : String
blockSegment =
    "block"


txSegment : String
txSegment =
    "tx"


relationSegment : String
relationSegment =
    "relation"


pathSegment : String
pathSegment =
    "path"


pathSeparator : String
pathSeparator =
    ","


thing : Parser (Thing -> a) a
thing =
    oneOf
        [ s addressSegment
            |> P.slash P.string
            --|> P.questionMark (Q.string tableQuery |> Q.map (Maybe.andThen stringToAddressTable))
            |> map (\a -> Address a Nothing)
        , s addressSegment
            |> P.slash P.string
            |> P.slash (s "transactions")
            |> P.questionMark (Q.string "from" |> Q.map (Maybe.andThen (Iso8601.toTime >> Result.toMaybe)))
            |> P.questionMark (Q.string "to" |> Q.map (Maybe.andThen (Iso8601.toTime >> Result.toMaybe)))
            |> map (\a f t -> Address a (DateFilter.init f t |> Just))
        , s txSegment |> P.slash P.string |> map Tx
        , s blockSegment |> P.slash P.int |> map Block
        , s relationSegment
            |> P.slash P.string
            |> P.slash P.string
            |> map Relation
        ]


parsePath : Parser (List PathHopType -> a) a
parsePath =
    P.custom "PATH" <|
        \segment ->
            Just (String.split pathSeparator segment |> List.filterMap stringToHop)


addressRoute : { network : String, address : String } -> Route
addressRoute { network, address } =
    Address address Nothing |> Network network


addressRouteWithFilter : { network : String, address : String, filter : Maybe DateFilterRaw } -> Route
addressRouteWithFilter { network, address, filter } =
    Address address filter |> Network network


txRoute : { network : String, txHash : String } -> Route
txRoute { network, txHash } =
    Tx txHash |> Network network


parseCurrency : Config -> Parser (String -> a) a
parseCurrency c =
    P.custom "CURRENCY" <|
        \segment ->
            List.Extra.find ((==) segment) c.networks


pathRoute : String -> List PathHopType -> Route
pathRoute network path =
    Path network path


aggEdgeRoute : { network : String, a : String, b : String } -> Route
aggEdgeRoute { network, a, b } =
    Relation a b
        |> Network network
