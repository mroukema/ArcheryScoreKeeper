module Target.Types exposing (ArrowSpec, FloatPosition, Score, ViewBox)

{-| Shapes that targets and arrows share.
-}


type alias FloatPosition =
    { x : Float
    , y : Float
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
