module Arrow.Drawing exposing (arrow)

import Arrow.Color as ArrowColor exposing (ArrowColor)
import String exposing (fromFloat)
import Svg exposing (Svg)
import Svg.Attributes exposing (cx, cy, d, fill, id, opacity, r, stroke, strokeWidth, transform)
import Target.Types exposing (ArrowSpec)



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


arrowSvgView : Float -> ArrowColor -> Bool -> List (Svg msg)
arrowSvgView radius color selected =
    case selected of
        True ->
            List.concat [ arrowBase radius color, selectionHighlight radius ]

        False ->
            arrowBase radius color


arrow : List (Svg.Attribute msg) -> { selected : Bool, color : Maybe ArrowColor } -> ArrowSpec -> Svg msg
arrow attributes { selected, color } { radius, pos } =
    Svg.g
        (transform ("translate(" ++ fromFloat pos.x ++ ", " ++ fromFloat pos.y ++ ")")
            :: attributes
        )
        (arrowSvgView radius (Maybe.withDefault ArrowColor.white color) selected)


arrowBase : Float -> ArrowColor -> List (Svg msg)
arrowBase radius color =
    let
        -- The cross stays inside the thinnest arrows.
        reach =
            fromFloat (radius * 0.46)

        line =
            strokeWidth (fromFloat (min 0.1 (radius * 0.32)))

        -- On a large target an arrow can be too small to see.
        marker =
            if radius < 0.3 then
                [ Svg.circle [ cx "0", cy "0", r "0.7", fill (ArrowColor.toCss color), opacity "0.5" ] []
                , Svg.circle [ cx "0", cy "0", r "0.7", fill "none", stroke "black", strokeWidth "0.1" ] []
                ]

            else
                []
    in
    marker
        ++ [ Svg.circle
                [ cx "0"
                , cy "0"
                , r (fromFloat radius)
                , fill (ArrowColor.toCss color)
                , stroke "black"
                , line
                , id "arrowCircle"
                ]
                []
           , Svg.path [ d ("M -" ++ reach ++ " 0 L " ++ reach ++ " 0 M 0 -" ++ reach ++ " L 0 " ++ reach), stroke (ArrowColor.toCss (ArrowColor.onTop color)), line, id "Center" ] []
           ]
