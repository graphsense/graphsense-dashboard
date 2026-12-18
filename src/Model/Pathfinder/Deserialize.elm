module Model.Pathfinder.Deserialize exposing (Deserialized, DeserializedAggEdge, DeserializedAnnotation, DeserializedThing, Deserializing)

import Color exposing (Color)
import Model.Pathfinder.Id exposing (Id)
import Set exposing (Set)


{-| What a bulk tx request of an opened graph was made for: the file, the
network asked, and the `generation` of the graph.
-}
type alias Deserializing =
    { deserialized : Deserialized
    , network : String
    , generation : Int
    }


type alias Deserialized =
    { name : String
    , addresses : List DeserializedThing
    , txs : List DeserializedThing
    , annotations : List DeserializedAnnotation
    , aggEdges : List DeserializedAggEdge
    }


type alias DeserializedAnnotation =
    { id : Id
    , label : String
    , color : Maybe Color
    }


type alias DeserializedThing =
    { id : Id
    , x : Float
    , y : Float
    , isStartingPoint : Bool
    , index : Int
    }


type alias DeserializedAggEdge =
    { a : Id
    , b : Id
    , txs : Set Id
    , labelOffset : Maybe { x : Float, y : Float }
    }
