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

arrowSvgView : Float -> Bool -> Bool -> List (Svg msg)
arrowSvgView radius hasLabel selected =
    case selected of
        True ->
            List.concat [ arrowBase radius hasLabel, selectionHighlight radius ]

        False ->
            arrowBase radius hasLabel


{-| An arrow with a label, such as its number, shows it in the middle. That is
larger than most arrows, so `magnified` arrows have a smaller one.
-}
arrow : List (Svg.Attribute msg) -> { selected : Bool, magnified : Bool, label : Maybe String } -> ArrowSpec -> Svg msg
arrow attributes { selected, magnified, label } { radius, pos } =
    Svg.g
        (transform ("translate(" ++ fromFloat pos.x ++ ", " ++ fromFloat pos.y ++ ")")
            :: attributes
        )
        (arrowSvgView radius (label /= Nothing) selected ++ labelView magnified label)


labelView : Bool -> Maybe String -> List (Svg msg)
labelView magnified label =
    let
        size =
            if magnified then
                1.1

            else
                2.8
    in
    case label of
        Just shown ->
            [ Svg.text_
                [ Svg.Attributes.class "arrowLabel"
                , Svg.Attributes.fontSize (fromFloat size)
                , Svg.Attributes.fontWeight "bold"
                , Svg.Attributes.textAnchor "middle"
                , Svg.Attributes.dy ".36em"
                , Svg.Attributes.pointerEvents "none"
                , fill "black"
                , stroke "white"
                , strokeWidth (fromFloat (size * 0.22))
                , Svg.Attributes.style "paint-order: stroke"
                ]
                [ Svg.text shown ]
            ]

        Nothing ->
            []


arrowBase : Float -> Bool -> List (Svg msg)
arrowBase radius hasLabel =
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
    ]
        ++ (if hasLabel then
                []

            else
                [ Svg.path [ d ("M -" ++ reach ++ " 0 L " ++ reach ++ " 0 M 0 -" ++ reach ++ " L 0 " ++ reach), stroke "black", line, id "Center" ] [] ]
           )
