module Format exposing (Format, builtIn, describe, maxArrows, maxEnds, maxScore)

{-| Prescribed rounds: how many ends of how many arrows, on which target.
-}

import Target exposing (Face(..), Rules)


type alias Format =
    { name : String
    , rules : Rules
    , ends : Int
    , arrows : Int
    }


maxEnds : Int
maxEnds =
    60


maxArrows : Int
maxArrows =
    12


builtIn : List Format
builtIn =
    let
        tenRing =
            { face = TenRing, innerX = False }

        field =
            { face = Field, innerX = False }
    in
    [ Format "WA 18 m Indoor" tenRing 20 3
    , Format "Half WA 18 m Indoor" tenRing 10 3
    , Format "WA 720 Outdoor" tenRing 12 6
    , Format "Half WA 720 Outdoor" tenRing 6 6
    , Format "Field, 24 targets" field 24 3
    , Format "Field, 12 targets" field 12 3
    ]


maxScore : Format -> Int
maxScore { rules, ends, arrows } =
    ends * arrows * Target.maxScore rules.face


describe : Format -> String
describe format =
    Target.faceName format.rules.face
        ++ ", "
        ++ String.fromInt format.ends
        ++ (if format.ends == 1 then
                " end of "

            else
                " ends of "
           )
        ++ String.fromInt format.arrows
        ++ ", maximum "
        ++ String.fromInt (maxScore format)
