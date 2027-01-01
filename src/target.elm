module Target exposing (Target, defaultScoringOptions, distance, fieldTarget, fieldTargetElement, pageToTargetCoordinates, scorePos, tenRingTarget, tenRingTargetElement, tenRingTargetId, viewBoxToAttributeString)

import String exposing (fromFloat, fromInt)
import Svg exposing (svg, Attribute, Svg)
import Svg.Attributes exposing (x, y, width, height, viewBox, cx, cy, r, fill, stroke, strokeWidth, d, id, version)
import Svg.Attributes as SvgAttr
import Types exposing (..)
import Element exposing (Element, px) 
import Browser.Dom as Dom


--Model


viewBoxToAttributeString : ViewBox -> String
viewBoxToAttributeString viewBox =
    ""
        ++ fromFloat viewBox.left
        ++ " "
        ++ fromFloat viewBox.top
        ++ " "
        ++ fromFloat viewBox.width
        ++ " "
        ++ fromFloat viewBox.height


{-| Convert a position on the page to target units, given where the target
element is on the page.
-}
pageToTargetCoordinates : { a | x : Float, y : Float, width : Float, height : Float } -> ViewBox -> FloatPosition -> FloatPosition
pageToTargetCoordinates element viewBox pos =
    { x = (pos.x - element.x) * (viewBox.width / element.width) + viewBox.left
    , y = (pos.y - element.y) * (viewBox.height / element.height) + viewBox.top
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
    { view : Svg msg
    , spec : TargetSpec
    , viewBox : ViewBox
    }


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
    , TargetRingSpec 3.5 0.1 "none" "black" (Score "5" 5)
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
    { view = targetGenerator fieldTargetSpec
    , spec = fieldTargetSpec
    , viewBox = ViewBox -40 -40 80 80
    }

tenRingTarget : Target msg
tenRingTarget =
    { view = targetGenerator tenRingSpec
    , spec = tenRingSpec
    , viewBox = ViewBox -45 -45 90 90
    }

fieldTargetElement : { a | viewport : Maybe Dom.Viewport } -> List (Svg msg) -> Element msg
fieldTargetElement model overlay =
    targetElement model "FieldTarget" fieldTarget overlay


tenRingTargetId : String
tenRingTargetId =
    "TenRingTarget"


tenRingTargetElement : { a | viewport : Maybe Dom.Viewport } -> List (Svg msg) -> Element msg
tenRingTargetElement model overlay =
    targetElement model tenRingTargetId tenRingTarget overlay


targetElement : { a | viewport : Maybe Dom.Viewport } -> String -> Target msg -> List (Svg msg) -> Element msg
targetElement { viewport } elementId target overlay =
    let
        size =
            case viewport of
                Just value ->
                    min (floor value.viewport.width) (floor value.viewport.height) |> px

                Nothing ->
                    0 |> px
    in
    svg
        [ SvgAttr.version "1.1"
        , SvgAttr.width "100%"
        , SvgAttr.height "100%"
        , SvgAttr.viewBox <| viewBoxToAttributeString target.viewBox
        , SvgAttr.id elementId
        , SvgAttr.style "touch-action: manipulation"
        ]
        (target.view :: overlay)
        |> Element.html
        |> Element.el [ Element.height size, Element.width size ]
