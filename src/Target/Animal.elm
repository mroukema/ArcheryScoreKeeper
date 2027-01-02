module Target.Animal exposing (Animal, Zone, bear, squirrel, zoneAt)

{-| Animal faces. The drawings are separate files; the zones here follow the
white lines in them.

The scores are those of the first arrow in an NFAA or IFAA animal round.

-}

import Target.Types exposing (ArrowSpec, FloatPosition, Score)


{-| `href` is the drawing and `width` and `height` its size. The square with
middle `middle` and sides of `side` is the part to show. All of these are in the
units of the drawing, and `zones` are in target units.
-}
type alias Animal =
    { href : String
    , width : Float
    , height : Float
    , middle : FloatPosition
    , side : Float
    , zones : List Zone
    }


{-| The outline is a polygon.
-}
type alias Zone =
    { outline : List FloatPosition
    , color : String
    , score : Score
    }


{-| How many target units the sides of the shown square are.
-}
shownSize : Float
shownSize =
    90


{-| Zones are ordered from the highest score. An arrow that touches a line is inside it,
unless lines score down.
-}
zoneAt : Bool -> ArrowSpec -> Animal -> Maybe Zone
zoneAt linesDown arrow animal =
    List.filter (\zone -> isIn linesDown arrow zone.outline) animal.zones
        |> List.head



-- Faces


bear : Animal
bear =
    let
        toTarget =
            List.map (place { x = 431, y = 580 } 820)
    in
    { href = "bear-target-face.svg"
    , width = 841
    , height = 1189
    , middle = { x = 431, y = 580 }
    , side = 820
    , zones =
        [ vital (toTarget (List.map (rotateAndMove -16 { x = 505, y = 605 }) (capsule 108 74)))
        , wound <|
            toTarget <|
                curves ( 366, 345 )
                    [ ( ( 350, 275 ), ( 415, 248 ), ( 475, 275 ) )
                    , ( ( 510, 290 ), ( 525, 318 ), ( 532, 336 ) )
                    , ( ( 595, 365 ), ( 645, 445 ), ( 675, 565 ) )
                    , ( ( 705, 685 ), ( 715, 825 ), ( 655, 895 ) )
                    , ( ( 595, 960 ), ( 485, 955 ), ( 445, 875 ) )
                    , ( ( 420, 825 ), ( 425, 745 ), ( 415, 675 ) )
                    , ( ( 405, 605 ), ( 375, 545 ), ( 366, 470 ) )
                    ]
        ]
    }


squirrel : Animal
squirrel =
    let
        toTarget =
            List.map (place { x = 216, y = 178 } 432)
    in
    { href = "squirrel-target-face.svg"
    , width = 432
    , height = 356
    , middle = { x = 216, y = 178 }
    , side = 432
    , zones =
        [ Zone (toTarget (List.map (rotateAndMove 0 { x = 174, y = 198 }) (ellipse 12.5 12.5))) "#ff9d2e" (Score "21" 21)
        , vital (toTarget (List.map (rotateAndMove 24 { x = 174, y = 198 }) (ellipse 58.5 38)))
        , wound <|
            toTarget <|
                curves ( 50, 192 )
                    [ ( ( 50, 164 ), ( 64, 142 ), ( 86, 132 ) )
                    , ( ( 108, 122 ), ( 132, 126 ), ( 158, 128 ) )
                    , ( ( 186, 130 ), ( 212, 116 ), ( 240, 118 ) )
                    , ( ( 272, 120 ), ( 292, 146 ), ( 294, 180 ) )
                    , ( ( 296, 210 ), ( 286, 244 ), ( 272, 265 ) )
                    , ( ( 272, 265 ), ( 186, 286 ), ( 186, 286 ) )
                    , ( ( 172, 276 ), ( 164, 258 ), ( 158, 238 ) )
                    , ( ( 142, 230 ), ( 122, 222 ), ( 104, 220 ) )
                    , ( ( 88, 228 ), ( 72, 236 ), ( 58, 234 ) )
                    , ( ( 51, 232 ), ( 50, 214 ), ( 50, 192 ) )
                    ]
        ]
    }


vital : List FloatPosition -> Zone
vital outline =
    Zone outline "#ffe552" (Score "20" 20)


wound : List FloatPosition -> Zone
wound outline =
    Zone outline "#a9c98a" (Score "18" 18)



-- Shapes


{-| From the units of the drawing to target units.
-}
place : FloatPosition -> Float -> FloatPosition -> FloatPosition
place middle side { x, y } =
    { x = (x - middle.x) * shownSize / side
    , y = (y - middle.y) * shownSize / side
    }


rotateAndMove : Float -> FloatPosition -> FloatPosition -> FloatPosition
rotateAndMove angle to { x, y } =
    { x = to.x + x * cos (degrees angle) - y * sin (degrees angle)
    , y = to.y + x * sin (degrees angle) + y * cos (degrees angle)
    }


ellipse : Float -> Float -> List FloatPosition
ellipse radiusX radiusY =
    List.range 0 71
        |> List.map (\step -> degrees (5 * toFloat step))
        |> List.map (\angle -> { x = radiusX * cos angle, y = radiusY * sin angle })


{-| Two half circles joined by straight sides of twice `reach`.
-}
capsule : Float -> Float -> List FloatPosition
capsule radius reach =
    let
        half from y =
            List.range 0 36
                |> List.map (\step -> degrees (from + 5 * toFloat step))
                |> List.map (\angle -> { x = radius * cos angle, y = y + radius * sin angle })
    in
    half 0 reach ++ half 180 -reach


{-| Bézier curves as in the C command of a path: two control points and the end.
-}
curves : ( Float, Float ) -> List ( ( Float, Float ), ( Float, Float ), ( Float, Float ) ) -> List FloatPosition
curves start list =
    let
        steps =
            16

        follow ( control1, control2, end ) ( from, points ) =
            ( end
            , points
                ++ List.map (\step -> bezier from control1 control2 end (toFloat step / steps)) (List.range 1 steps)
            )
    in
    Tuple.second (List.foldl follow ( start, [] ) list)


bezier : ( Float, Float ) -> ( Float, Float ) -> ( Float, Float ) -> ( Float, Float ) -> Float -> FloatPosition
bezier a b c d t =
    let
        along part =
            ((1 - t) ^ 3 * part a)
                + (3 * (1 - t) ^ 2 * t * part b)
                + (3 * (1 - t) * t ^ 2 * part c)
                + (t ^ 3 * part d)
    in
    { x = along Tuple.first, y = along Tuple.second }



-- Hits


isIn : Bool -> ArrowSpec -> List FloatPosition -> Bool
isIn linesDown { pos, radius } outline =
    let
        sides =
            List.map2 Tuple.pair outline (List.drop 1 outline ++ List.take 1 outline)

        -- A line from a point inside crosses the outline an odd number of times.
        crossings =
            List.filter
                (\( a, b ) ->
                    ((a.y > pos.y) /= (b.y > pos.y))
                        && (pos.x < (b.x - a.x) * (pos.y - a.y) / (b.y - a.y) + a.x)
                )
                sides

        middleIsIn =
            modBy 2 (List.length crossings) == 1

        touchesLine =
            List.any (\side -> distanceToSide pos side < radius) sides
    in
    if linesDown then
        middleIsIn && not touchesLine

    else
        middleIsIn || touchesLine


distanceToSide : FloatPosition -> ( FloatPosition, FloatPosition ) -> Float
distanceToSide pos ( a, b ) =
    let
        dx =
            b.x - a.x

        dy =
            b.y - a.y

        lengthSquared =
            dx ^ 2 + dy ^ 2

        along =
            if lengthSquared == 0 then
                0

            else
                clamp 0 1 (((pos.x - a.x) * dx + (pos.y - a.y) * dy) / lengthSquared)
    in
    sqrt ((pos.x - a.x - along * dx) ^ 2 + (pos.y - a.y - along * dy) ^ 2)
