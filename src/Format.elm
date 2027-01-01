module Format exposing (Format, Stage, arrowsPerEnd, builtIn, describe, endCount, maxArrows, maxEnds, maxScore, stageOf)

{-| Prescribed rounds: how many ends of how many arrows, on which targets and
from which distances.
-}

import Distance exposing (Distance, Unit(..))
import Target exposing (Face(..), Rules)


{-| The stages are shot in order.
-}
type alias Format =
    { name : String
    , stages : List Stage
    }


{-| A number of ends that are all the same. Without a distance in the rules it
is up to the shooter.
-}
type alias Stage =
    { rules : Rules
    , ends : Int
    , arrows : Int
    }


{-| Of the whole round.
-}
maxEnds : Int
maxEnds =
    60


maxArrows : Int
maxArrows =
    12


builtIn : List Format
builtIn =
    let
        on face distance =
            { face = face, innerX = False, distance = distance }

        metres amount =
            Just (Distance amount Metres)

        yards amount =
            Just (Distance amount Yards)
    in
    [ Format "WA 18 m Indoor" [ Stage (on TenRing (metres 18)) 20 3 ]
    , Format "Half WA 18 m Indoor" [ Stage (on TenRing (metres 18)) 10 3 ]
    , Format "WA 720 Outdoor" [ Stage (on TenRing Nothing) 12 6 ]
    , Format "Half WA 720 Outdoor" [ Stage (on TenRing Nothing) 6 6 ]
    , Format "Field, 24 targets" [ Stage (on Field Nothing) 24 3 ]
    , Format "Field, 12 targets" [ Stage (on Field Nothing) 12 3 ]
    , Format "Field, 30 to 90 m"
        [ Stage (on Field (metres 30)) 4 3
        , Stage (on Field (metres 60)) 4 3
        , Stage (on Field (metres 90)) 4 3
        ]
    , Format "Animals, one arrow each"
        [ Stage (on Bear (yards 60)) 1 1
        , Stage (on Squirrel (yards 20)) 1 1
        , Stage (on Bear (yards 50)) 1 1
        , Stage (on Squirrel (yards 15)) 1 1
        , Stage (on Bear (yards 40)) 1 1
        , Stage (on Squirrel (yards 10)) 1 1
        ]
    ]


endCount : Format -> Int
endCount format =
    List.sum (List.map .ends format.stages)


maxScore : Format -> Int
maxScore format =
    List.sum (List.map (\{ rules, ends, arrows } -> ends * arrows * Target.maxScore rules.face) format.stages)


{-| The stage that an end is in, counting ends from 1.
-}
stageOf : Int -> Format -> Maybe Stage
stageOf endNumber format =
    let
        find number stages =
            case stages of
                stage :: rest ->
                    if number <= stage.ends then
                        Just stage

                    else
                        find (number - stage.ends) rest

                [] ->
                    Nothing
    in
    find endNumber format.stages


arrowsPerEnd : Stage -> String
arrowsPerEnd { ends, arrows } =
    String.fromInt ends
        ++ (if ends == 1 then
                " end of "

            else
                " ends of "
           )
        ++ String.fromInt arrows


describe : Format -> String
describe format =
    let
        most =
            "maximum " ++ String.fromInt (maxScore format)
    in
    String.join ", " <|
        case format.stages of
            [ stage ] ->
                [ Target.describe stage.rules, arrowsPerEnd stage, most ]

            stages ->
                let
                    distances =
                        distinct (List.filterMap (.rules >> .distance) stages)
                in
                [ String.fromInt (endCount format) ++ " ends" ]
                    ++ distinct (List.map (.rules >> .face >> Target.faceName) stages)
                    ++ (if List.length distances > 3 then
                            [ String.fromInt (List.length distances) ++ " distances" ]

                        else
                            List.map Distance.toString distances
                       )
                    ++ [ most ]


distinct : List a -> List a
distinct =
    List.foldl
        (\item found ->
            if List.member item found then
                found

            else
                found ++ [ item ]
        )
        []
