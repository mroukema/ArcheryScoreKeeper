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
        , r (max 1 (radius * 1.65) |> fromFloat)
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

        line =
            strokeWidth (fromFloat (min 0.1 (radius * 0.32)))

        -- On a large target an arrow can be too small to see.
        marker =
            if radius < 0.3 then
                [ Svg.circle [ cx "0", cy "0", r "0.7", fill "white", opacity "0.5" ] []
                , Svg.circle [ cx "0", cy "0", r "0.7", fill "none", stroke "black", strokeWidth "0.1" ] []
                ]

            else
                []
    in
    marker ++ [ Svg.circle
        [ cx "0"
        , cy "0"
        , r (fromFloat radius)
        , fill "white"
        , stroke "black"
        , line
        , id "arrowCircle"
        ]
        []
    , Svg.path [ d ("M -" ++ reach ++ " 0 L " ++ reach ++ " 0 M 0 -" ++ reach ++ " L 0 " ++ reach), stroke "black", line, id "Center" ] []
    ]
