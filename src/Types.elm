module Types exposing (BoundingBox, FloatPosition, IntPosition, ViewBox, ArrowSpec, Score, Shot)

type alias IntPosition =
    { x : Int
    , y : Int
    }


type alias FloatPosition =
    { x : Float
    , y : Float
    }


type alias BoundingBox =
    { bottom : Float
    , height : Float
    , left : Float
    , right : Float
    , top : Float
    , width : Float
    }


type alias ViewBox =
    { left : Float
    , top : Float
    , width : Float
    , height : Float
    }

type alias ArrowSpec =
    { radius : Float
    , pos : FloatPosition
    }
type alias Score =
    { label : String
    , value : Int
    }
type alias Shot =
    { arrow : ArrowSpec
    , score : Score
    }
