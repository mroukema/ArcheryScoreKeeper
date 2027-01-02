module Arrow.Labels exposing (Item, badge, most, view)

{-| The numbers of arrows on the target, next to the arrows.
-}

import Arrow.Color as ArrowColor
import Arrow.Single exposing (Tag)
import String exposing (fromFloat)
import Svg exposing (Svg)
import Svg.Attributes as SvgAttr
import Target.Types exposing (ArrowSpec, FloatPosition, ViewBox)


type alias Item =
    { arrow : ArrowSpec
    , single : Maybe Tag
    }


type alias Label =
    { arrow : ArrowSpec
    , tag : Tag
    , pos : FloatPosition
    }


{-| With more arrows than this their labels would cover the target.
-}
most : Int
most =
    12


{-| These go below the arrows, so that a label never hides one. The labels of
`still` arrows stay where they are while the `moving` ones are moved.
-}
view : ViewBox -> { still : List Item, moving : List Item } -> List (Svg msg)
view box { still, moving } =
    let
        stillArrows =
            List.map .arrow still

        center =
            middle stillArrows

        labels =
            place box center stillArrows still []
                |> place box center (stillArrows ++ List.map .arrow moving) moving
    in
    List.map lead labels ++ List.map (\{ pos, tag } -> badge 1 pos tag) labels


middle : List ArrowSpec -> FloatPosition
middle arrows =
    let
        average toNumber =
            List.sum (List.map (.pos >> toNumber) arrows) / toFloat (max 1 (List.length arrows))
    in
    FloatPosition (average .x) (average .y)


distance : FloatPosition -> FloatPosition -> Float
distance a b =
    sqrt ((a.x - b.x) ^ 2 + (a.y - b.y) ^ 2)


{-| One by one, the outermost first. They have the fewest ways out of a group.
-}
place : ViewBox -> FloatPosition -> List ArrowSpec -> List Item -> List Label -> List Label
place box center arrows items before =
    List.filterMap (\{ arrow, single } -> Maybe.map (Tuple.pair arrow) single) items
        |> List.sortBy (\( arrow, _ ) -> negate (distance arrow.pos center))
        |> List.foldl (\( arrow, tag ) labels -> Label arrow tag (bestPosition box center arrows labels arrow tag) :: labels) before


{-| Close to the arrow and away from the middle of the group, as long as that is
not on other arrows or labels, or off the target.
-}
bestPosition : ViewBox -> FloatPosition -> List ArrowSpec -> List Label -> ArrowSpec -> Tag -> FloatPosition
bestPosition box center arrows labels arrow tag =
    let
        outward =
            atan2 (arrow.pos.y - center.y) (arrow.pos.x - center.x)

        width =
            widthOf tag

        candidate gap step =
            let
                angle =
                    toFloat step * pi / 8

                reach =
                    visibleRadius arrow + 0.35 + gap
            in
            { pos =
                { x = arrow.pos.x + cos angle * (reach + width / 2)
                , y = arrow.pos.y + sin angle * (reach + height / 2)
                }
            , cost = gap * 2 + (1 - cos (angle - outward)) * 1.2
            }

        outside low size position half =
            position - half < low || position + half > low + size

        total { pos, cost } =
            cost
                + (if outside box.left box.width pos.x (width / 2) || outside box.top box.height pos.y (height / 2) then
                    100

                   else
                    0
                  )
                + 80
                * toFloat (List.length (List.filter (overlaps pos width) labels))
                + 60
                * toFloat (List.length (List.filter (covers pos width) arrows))
    in
    List.concatMap (\gap -> List.map (candidate gap) (List.range 0 15)) [ 0, 1.5, 3, 4.5, 6, 8 ]
        |> List.map (\option -> ( total option, option.pos ))
        |> List.foldl
            (\( cost, pos ) best ->
                case best of
                    Just ( lowest, _ ) ->
                        if cost < lowest then
                            Just ( cost, pos )

                        else
                            best

                    Nothing ->
                        Just ( cost, pos )
            )
            Nothing
        |> Maybe.map Tuple.second
        |> Maybe.withDefault arrow.pos


overlaps : FloatPosition -> Float -> Label -> Bool
overlaps pos width other =
    abs (pos.x - other.pos.x) < (width + widthOf other.tag) / 2 + 0.2 && abs (pos.y - other.pos.y) < height + 0.2


covers : FloatPosition -> Float -> ArrowSpec -> Bool
covers pos width arrow =
    let
        aside =
            max 0 (abs (pos.x - arrow.pos.x) - width / 2)

        above =
            max 0 (abs (pos.y - arrow.pos.y) - height / 2)
    in
    sqrt (aside ^ 2 + above ^ 2) < visibleRadius arrow + 0.15


{-| Thin arrows have a marker.
-}
visibleRadius : ArrowSpec -> Float
visibleRadius arrow =
    max 0.7 arrow.radius


height : Float
height =
    2.9


widthOf : Tag -> Float
widthOf { label } =
    let
        letter char =
            if List.member (Char.toUpper char) [ 'M', 'W', '@', '%' ] then
                2.4

            else
                1.7
    in
    1.3 + List.sum (List.map letter (String.toList label))


{-| The line from an arrow to its label.
-}
lead : Label -> Svg msg
lead { arrow, pos } =
    let
        line color width =
            Svg.line
                [ SvgAttr.x1 (fromFloat arrow.pos.x)
                , SvgAttr.y1 (fromFloat arrow.pos.y)
                , SvgAttr.x2 (fromFloat pos.x)
                , SvgAttr.y2 (fromFloat pos.y)
                , SvgAttr.stroke color
                , SvgAttr.strokeWidth width
                ]
                []
    in
    Svg.g [ SvgAttr.pointerEvents "none" ] [ line "white" "0.55", line edge "0.25" ]


edge : String
edge =
    "#14242a"


{-| The number in a box, with this position in the middle.
-}
badge : Float -> FloatPosition -> Tag -> Svg msg
badge scale pos tag =
    let
        color =
            Maybe.withDefault ArrowColor.white tag.color

        width =
            widthOf tag
    in
    Svg.g
        [ SvgAttr.transform ("translate(" ++ fromFloat pos.x ++ ", " ++ fromFloat pos.y ++ ") scale(" ++ fromFloat scale ++ ")")
        , SvgAttr.class "arrowLabel"
        , SvgAttr.pointerEvents "none"
        ]
        [ Svg.rect
            [ SvgAttr.x (fromFloat (-width / 2))
            , SvgAttr.y (fromFloat (-height / 2))
            , SvgAttr.width (fromFloat width)
            , SvgAttr.height (fromFloat height)
            , SvgAttr.rx "0.8"
            , SvgAttr.fill (ArrowColor.toCss color)
            , SvgAttr.stroke edge
            , SvgAttr.strokeWidth "0.18"
            ]
            []
        , Svg.text_
            [ SvgAttr.fontSize "2.5"
            , SvgAttr.fontWeight "bold"
            , SvgAttr.textAnchor "middle"
            , SvgAttr.dy ".36em"
            , SvgAttr.fill (ArrowColor.toCss (ArrowColor.onTop color))
            ]
            [ Svg.text tag.label ]
        ]
