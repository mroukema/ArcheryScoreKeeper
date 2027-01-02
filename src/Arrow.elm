module Arrow exposing (arrow)

import Types exposing (ArrowSpec)
import Svg exposing (Svg)
import Svg.Attributes exposing (stroke, strokeWidth, fill, cx, cy, r, d, id, opacity, transform)
import String exposing (fromFloat)

-- View 

selectionHighlight : Float -> List (Svg msg)
selectionHighlight radius =
    [ Svg.circle
        [ cx "0"
        , cy "0"
        , r (radius * 1.65 |> fromFloat)
        , fill "blue"
        , opacity ".4"
        , id "selectedHighlight"
        ]
        []
    ]

arrowSvgView : Float -> Bool -> List (Svg msg)
arrowSvgView radius selected =
    case selected of
        True ->
            List.concat [ arrowBase radius, selectionHighlight radius ]

        False ->
            arrowBase radius


arrow : List (Svg.Attribute msg) -> Bool -> ArrowSpec -> Svg msg
arrow attributes selected { radius, pos } =
    Svg.g
        (transform ("translate(" ++ fromFloat pos.x ++ ", " ++ fromFloat pos.y ++ ")")
            :: attributes
        )
        (arrowSvgView radius selected)


arrowBase : Float -> List (Svg msg)
arrowBase radius =
    let
        -- The cross stays inside the thinnest arrows.
        reach =
            fromFloat (radius * 0.46)
    in
    [ Svg.circle
        [ cx "0"
        , cy "0"
        , r (fromFloat radius)
        , fill "white"
        , stroke "black"
        , strokeWidth (fromFloat 0.1)
        , id "arrowCircle"
        ]
        []
    , Svg.path [ d ("M -" ++ reach ++ " 0 L " ++ reach ++ " 0 M 0 -" ++ reach ++ " L 0 " ++ reach), stroke "black", strokeWidth "0.1", id "Center" ] []
    ]
