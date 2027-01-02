module Target exposing (Face(..), Rules, assumedSize, changeFace, defaultRules, describe, describeFace, distance, elementId, faceName, faces, hasX, isPossibleSize, maxScore, pageToTargetCoordinates, place, ringColor, scoreArrow, sizeLabel, sizeToString, targetElement, usualSize, usualSizes, view, viewBox)

import Arrow.Type exposing (ArrowType)
import Distance exposing (Distance)
import Element exposing (Element, px)
import String exposing (fromFloat)
import Svg exposing (Attribute, Svg, svg)
import Svg.Attributes as SvgAttr exposing (cx, cy, d, fill, id, r, stroke, strokeWidth)
import Target.Animal as Animal exposing (Animal)
import Target.Types exposing (ArrowSpec, FloatPosition, Score, ViewBox)



--Model


type Face
    = TenRing
    | Field
    | Bear
    | Squirrel


{-| What an end is shot on. With `innerX` an arrow touching the X line scores
down, so only arrows completely inside it are an X. Otherwise it scores up. The
distance is only a label, and can be unknown.

The size is in centimetres, and decides how large an arrow is on the target.
Without one the scale is what it always was before there were sizes.

-}
type alias Rules =
    { face : Face
    , innerX : Bool
    , distance : Maybe Distance
    , size : Maybe Float
    }


defaultRules : Rules
defaultRules =
    { face = TenRing
    , innerX = True
    , distance = Nothing
    , size = Nothing
    }


faces : List Face
faces =
    [ TenRing, Field, Bear, Squirrel ]


faceName : Face -> String
faceName face =
    case face of
        TenRing ->
            "Ten ring"

        Field ->
            "Field"

        Bear ->
            "Black bear"

        Squirrel ->
            "Squirrel"


{-| What is measured for the size.
-}
sizeLabel : Face -> String
sizeLabel face =
    case (targetFor face).scoring of
        Rings _ ->
            "Target diameter"

        Zones _ ->
            "Width of the paper"


{-| The sizes that are for sale. Others are possible too.
-}
usualSizes : Face -> List Float
usualSizes face =
    case face of
        TenRing ->
            [ 40, 60, 80, 122 ]

        Field ->
            [ 20, 40, 60, 80 ]

        Bear ->
            [ 84.1 ]

        Squirrel ->
            [ 43.2 ]


{-| The size to start with, if there is only one usual size.
-}
usualSize : Face -> Maybe Float
usualSize face =
    case usualSizes face of
        [ size ] ->
            Just size

        _ ->
            Nothing


isPossibleSize : Float -> Bool
isPossibleSize size =
    size >= 5 && size <= 200


sizeToString : Float -> String
sizeToString size =
    fromFloat size ++ " cm"


changeFace : Face -> Rules -> Rules
changeFace face rules =
    if rules.face == face then
        rules

    else
        { rules | face = face, size = usualSize face }


{-| How many target units the size is.
-}
unitsAcross : Face -> Float
unitsAcross face =
    case (targetFor face).scoring of
        Rings _ ->
            80

        Zones animal ->
            animal.width * (targetFor face).viewBox.width / animal.side


{-| The scale without a size.
-}
assumedMillimetresPerUnit : Float
assumedMillimetresPerUnit =
    5


{-| What a target without a size is taken for, in whole centimetres.
-}
assumedSize : Face -> Float
assumedSize face =
    toFloat (round (unitsAcross face * assumedMillimetresPerUnit / 10))


millimetresPerUnit : { a | face : Face, size : Maybe Float } -> Float
millimetresPerUnit { face, size } =
    case size of
        Just centimetres ->
            centimetres * 10 / unitsAcross face

        Nothing ->
            assumedMillimetresPerUnit


{-| An arrow as it is drawn and scored on a target.
-}
place : { a | face : Face, size : Maybe Float } -> FloatPosition -> ArrowType -> ArrowSpec
place rules pos arrow =
    ArrowSpec (arrow.diameter / 2 / millimetresPerUnit rules) pos


{-| The target with, if known, the size.
-}
describeFace : { a | face : Face, size : Maybe Float } -> String
describeFace { face, size } =
    case size of
        Just known ->
            faceName face ++ " " ++ sizeToString known

        Nothing ->
            faceName face


{-| The target with, if known, the size and distance.
-}
describe : { a | face : Face, size : Maybe Float, distance : Maybe Distance } -> String
describe rules =
    case rules.distance of
        Just known ->
            describeFace rules ++ ", " ++ Distance.toString known

        Nothing ->
            describeFace rules


{-| The most one arrow can score.
-}
maxScore : Face -> Int
maxScore face =
    List.map (.score >> .value) (scoreColors face)
        |> List.maximum
        |> Maybe.withDefault 0


hasX : Face -> Bool
hasX face =
    List.any (\{ score } -> score.label == "X") (scoreColors face)


{-| Every score on the target, with its color there.
-}
scoreColors : Face -> List { score : Score, color : String }
scoreColors face =
    case (targetFor face).scoring of
        Rings rings ->
            List.map (\ring -> { score = ring.score, color = ring.ringColor }) rings

        Zones animal ->
            List.map (\{ score, color } -> { score = score, color = color }) animal.zones


type alias Shot =
    { arrow : ArrowSpec
    , score : Score
    }


scoreArrow : Rules -> ArrowSpec -> Shot
scoreArrow rules arrow =
    case (targetFor rules.face).scoring of
        Rings rings ->
            scorePos { defaultScoringOptions | innerXs = rules.innerX } rings arrow

        Zones animal ->
            Animal.zoneAt arrow animal
                |> Maybe.map (\zone -> Shot arrow zone.score)
                |> Maybe.withDefault (compareShot arrow)


viewBoxToAttributeString : ViewBox -> String
viewBoxToAttributeString box =
    ""
        ++ fromFloat box.left
        ++ " "
        ++ fromFloat box.top
        ++ " "
        ++ fromFloat box.width
        ++ " "
        ++ fromFloat box.height


{-| Convert a position on the page to target units, given where the target
element is on the page.
-}
pageToTargetCoordinates : { a | x : Float, y : Float, width : Float, height : Float } -> ViewBox -> FloatPosition -> FloatPosition
pageToTargetCoordinates element box pos =
    { x = (pos.x - element.x) * (box.width / element.width) + box.left
    , y = (pos.y - element.y) * (box.height / element.height) + box.top
    }


type LineBreakOption
    = Up
    | Down
    | Center


type alias ScoringOptions =
    { lineBreak : LineBreakOption
    , inner10s : Bool
    , innerXs : Bool
    }


defaultScoringOptions : ScoringOptions
defaultScoringOptions =
    { lineBreak = Up
    , inner10s = False
    , innerXs = True
    }


scorePos : ScoringOptions -> TargetSpec -> ArrowSpec -> Shot
scorePos options targetSpec arrow =
    List.foldr (foldOp options) (compareShot arrow) targetSpec


foldOp : ScoringOptions -> TargetRingSpec -> Shot -> Shot
foldOp options targetRingSpec currentShot =
    let
        lineBreak =
            getLineBreakOptionForCurrentRing options targetRingSpec
    in
    case
        withinRingBounds lineBreak targetRingSpec.radius currentShot.arrow
            && targetScoreGreater targetRingSpec currentShot
    of
        True ->
            { currentShot | score = targetRingSpec.score }

        False ->
            currentShot


getLineBreakOptionForCurrentRing : ScoringOptions -> TargetRingSpec -> LineBreakOption
getLineBreakOptionForCurrentRing options targetRingSpec =
    case targetRingSpec.score.label of
        "X" ->
            if options.innerXs then
                Down

            else
                options.lineBreak

        "10" ->
            if options.inner10s then
                Down

            else
                options.lineBreak

        default ->
            options.lineBreak


targetScoreGreater : TargetRingSpec -> Shot -> Bool
targetScoreGreater targetSpec currentShot =
    targetSpec.score.value > currentShot.score.value


withinRingBounds : LineBreakOption -> Float -> ArrowSpec -> Bool
withinRingBounds lineBreak targetRingRadius arrow =
    let
        lineBreakDistanceCorrection =
            case lineBreak of
                Up ->
                    -1 * arrow.radius

                Down ->
                    arrow.radius

                Center ->
                    0
    in
    targetRingRadius > (distanceFromCenter arrow.pos + lineBreakDistanceCorrection)


compareShot : ArrowSpec -> Shot
compareShot arrow =
    Shot
        arrow
        (Score "M" 0)


distanceFromCenter : FloatPosition -> Float
distanceFromCenter pos =
    distance { x = 0, y = 0 } pos


distance : FloatPosition -> FloatPosition -> Float
distance posA posB =
    sqrt
        (((posA.x - posB.x)
            * (posA.x - posB.x)
         )
            + ((posA.y - posB.y)
                * (posA.y - posB.y)
              )
        )


type alias Target msg =
    { id : String
    , view : Svg msg
    , scoring : Scoring
    , viewBox : ViewBox
    }


type Scoring
    = Rings TargetSpec
    | Zones Animal


type alias TargetSpec =
    List TargetRingSpec


type alias TargetRingSpec =
    { radius : Float
    , lineThickness : Float
    , ringColor : String
    , lineColor : String
    , score : Score
    }


tenRingSpec : TargetSpec
tenRingSpec =
    [ TargetRingSpec 39.9 0.2 "white" "black" (Score "1" 1)
    , TargetRingSpec 35.9 0.2 "white" "black" (Score "2" 2)
    , TargetRingSpec 32 0.2 "black" "black" (Score "3" 3)
    , TargetRingSpec 27.9 0.2 "black" "white" (Score "4" 4)
    , TargetRingSpec 24 0.2 "#41b7c8" "black" (Score "5" 5)
    , TargetRingSpec 19.9 0.2 "#41b7c8" "black" (Score "6" 6)
    , TargetRingSpec 15.9 0.2 "#fd1b14" "black" (Score "7" 7)
    , TargetRingSpec 11.9 0.2 "#fd1b14" "black" (Score "8" 8)
    , TargetRingSpec 7.9 0.2 "#fff535" "black" (Score "9" 9)
    , TargetRingSpec 3.9 0.2 "#fff535" "black" (Score "10" 10)
    , TargetRingSpec 1.9 0.1 "#fff535" "black" (Score "X" 10)
    ]


fieldTargetSpec : TargetSpec
fieldTargetSpec =
    [ TargetRingSpec 39.5 0.1 "black" "white" (Score "1" 1)
    , TargetRingSpec 31.2 0.1 "black" "white" (Score "2" 2)
    , TargetRingSpec 23.5 0.1 "black" "white" (Score "3" 3)
    , TargetRingSpec 15.5 0.1 "black" "white" (Score "4" 4)
    , TargetRingSpec 7.5 0.1 "#FFE552" "none" (Score "5" 5)
    , TargetRingSpec 3.5 0.1 "none" "black" (Score "X" 5)
    ]



-- View


targetGenerator : List TargetRingSpec -> Svg msg
targetGenerator targetSpec =
    Svg.g [] <|
        List.append
            (List.map ringGenerator targetSpec)
            [ centerCrossHair ]


ringGenerator : TargetRingSpec -> Svg msg
ringGenerator ringSpec =
    Svg.circle (ringSpecToAttributeList ringSpec) []


ringSpecToAttributeList : TargetRingSpec -> List (Attribute msg)
ringSpecToAttributeList ringSpec =
    [ cx "0"
    , cy "0"
    , r (fromFloat ringSpec.radius)
    , fill ringSpec.ringColor
    , stroke ringSpec.lineColor
    , strokeWidth (fromFloat ringSpec.lineThickness)
    ]


centerCrossHair : Svg msg
centerCrossHair =
    Svg.path [ d "M -0.2 0 L 0.2 0 M 0 -0.2 L 0 0.2", stroke "black", strokeWidth "0.1", id "Center" ] []


fieldTarget : Target msg
fieldTarget =
    { id = "FieldTarget"
    , view = targetGenerator fieldTargetSpec
    , scoring = Rings fieldTargetSpec
    , viewBox = ViewBox -40 -40 80 80
    }


tenRingTarget : Target msg
tenRingTarget =
    { id = "TenRingTarget"
    , view = targetGenerator tenRingSpec
    , scoring = Rings tenRingSpec
    , viewBox = ViewBox -45 -45 90 90
    }


targetFor : Face -> Target msg
targetFor face =
    case face of
        TenRing ->
            tenRingTarget

        Field ->
            fieldTarget

        Bear ->
            animalTarget "BearTarget" Animal.bear

        Squirrel ->
            animalTarget "SquirrelTarget" Animal.squirrel


animalTarget : String -> Animal -> Target msg
animalTarget targetId animal =
    let
        box =
            ViewBox -45 -45 90 90
    in
    { id = targetId
    , view =
        Svg.g [ SvgAttr.pointerEvents "none" ]
            [ Svg.rect
                [ SvgAttr.x (fromFloat box.left)
                , SvgAttr.y (fromFloat box.top)
                , SvgAttr.width (fromFloat box.width)
                , SvgAttr.height (fromFloat box.height)
                , fill "white"
                ]
                []
            , Svg.image
                [ SvgAttr.xlinkHref animal.href
                , SvgAttr.width (fromFloat animal.width)
                , SvgAttr.height (fromFloat animal.height)
                , SvgAttr.transform
                    ("scale("
                        ++ fromFloat (box.width / animal.side)
                        ++ ") translate("
                        ++ fromFloat -animal.middle.x
                        ++ ", "
                        ++ fromFloat -animal.middle.y
                        ++ ")"
                    )
                ]
                []
            ]
    , scoring = Zones animal
    , viewBox = box
    }


{-| The color of the ring that gives this score, or Nothing for a miss. An X is
in the same color as the ring around it.
-}
ringColor : Face -> Score -> Maybe String
ringColor face score =
    scoreColors face
        |> List.filter (\ring -> ring.score.value == score.value)
        |> List.head
        |> Maybe.map .color


elementId : Face -> String
elementId face =
    (targetFor face).id


view : Face -> Svg msg
view face =
    (targetFor face).view


viewBox : Face -> ViewBox
viewBox face =
    (targetFor face).viewBox


{-| The size is in pixels.
-}
targetElement : Int -> Face -> List (Svg msg) -> Element msg
targetElement size face overlay =
    let
        target =
            targetFor face
    in
    svg
        [ SvgAttr.version "1.1"
        , SvgAttr.width "100%"
        , SvgAttr.height "100%"
        , SvgAttr.viewBox <| viewBoxToAttributeString target.viewBox
        , SvgAttr.id target.id
        , SvgAttr.style "touch-action: manipulation; user-select: none; -webkit-user-select: none; -webkit-touch-callout: none"
        ]
        (target.view :: overlay)
        |> Element.html
        |> Element.el [ Element.height (px size), Element.width (px size) ]
