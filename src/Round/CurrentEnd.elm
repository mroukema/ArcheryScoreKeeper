module Round.CurrentEnd exposing (Model, Msg, Quiver, chooseArrow, chooseSingle, finished, fromPlaced, isDragging, overlay, placed, removeArrow, rescore, scores, selectArrow, selectedArrow, singleChoices, singles, subscriptions, update, useForAll, withQuivers)

{-| The end currently being shot: placing, selecting and dragging arrows on the
target, and scoring them.
-}

import Arrow.Drawing as Arrow
import Arrow.Labels as ArrowLabels
import Arrow.Single as SingleArrow exposing (Tag)
import Arrow.Type exposing (ArrowType, Placed)
import Browser.Dom as Dom
import Browser.Events
import Dict exposing (Dict)
import Json.Decode as Decode
import Process
import Svg exposing (Svg)
import Svg.Attributes as SvgAttr
import Svg.Events
import Target exposing (Rules)
import Target.Types exposing (ArrowSpec, FloatPosition, Score)
import Task



-- Model


{-| `next` is the type of the arrows that are still to be placed. `limit` is how many arrows the end must have. Without it, it can be any number.
-}
type alias Model =
    { next : ArrowType
    , quivers : List Quiver
    , shots : Dict Int Shot
    , limit : Maybe Int
    , selected : Maybe Int
    , drag : Maybe Drag
    , press : Maybe Press
    , lens : Maybe Lens
    , touchId : Int
    }


type alias Shot =
    { arrow : ArrowSpec
    , score : Score
    , arrowType : ArrowType
    , single : Maybe Tag
    }


{-| The numbered arrows of a type, in the order they are shot.
-}
type alias Quiver =
    { arrow : ArrowType
    , singles : List Tag
    }


{-| A finger on the target that is not dragging an arrow. Once it has been held
for a moment it is `aiming`: the selected arrow follows it, and is placed where
it lifts. Until then it can still turn out to be a swipe or a tap.

With `native` the browser follows up a tap with mouse events.

-}
type alias Press =
    { start : FloatPosition
    , pos : FloatPosition
    , aiming : Bool
    , native : Bool
    }


{-| The magnifying glass. `finger` and `point`, the middle of the magnified
part, are on the target. `top` is the highest visible part of the target and
`pixel` the size of a pixel, both in target units.
-}
type alias Lens =
    { finger : FloatPosition
    , point : FloatPosition
    , top : Float
    , pixel : Float
    }


{-| `start` is where the press began on the page, `origin` is where the arrow
was on the target. `threshold` is how many pixels the press must travel before
it counts as a drag.
-}
type alias Drag =
    { index : Int
    , start : FloatPosition
    , origin : FloatPosition
    , threshold : Float
    , moved : Bool
    , wasSelected : Bool
    , byTouch : Bool
    }


init : List Quiver -> ArrowType -> Maybe Int -> Model
init quivers next limit =
    { next = next
    , quivers = quivers
    , shots = Dict.empty
    , limit = limit
    , selected = Just 1
    , drag = Nothing
    , press = Nothing
    , lens = Nothing
    , touchId = 0
    }


firstEmpty : Model -> Maybe Int
firstEmpty model =
    List.range 1 (Maybe.withDefault (Dict.size model.shots + 1) model.limit)
        |> List.filter (\index -> not (Dict.member index model.shots))
        |> List.head


{-| The shots in shooting order, once every arrow has been placed. Without a
limit one arrow is enough.
-}
finished : Model -> Maybe (List Shot)
finished model =
    if Dict.size model.shots >= Maybe.withDefault 1 model.limit then
        Just (Dict.values model.shots)

    else
        Nothing


{-| The arrows placed so far.
-}
placed : Model -> List Placed
placed model =
    List.map (\shot -> Placed shot.arrow.pos shot.arrowType shot.single) (Dict.values model.shots)


{-| An end with arrows already placed, ready for the next one if there is room.
-}
fromPlaced : Rules -> List Quiver -> ArrowType -> Maybe Int -> List Placed -> Model
fromPlaced rules quivers next limit arrows =
    let
        shots =
            List.take (Maybe.withDefault (List.length arrows) limit) arrows
                |> List.indexedMap (\index { pos, arrow, single } -> ( index + 1, toShot rules arrow single pos ))
                |> Dict.fromList

        model =
            init quivers next limit
    in
    selectNext { model | shots = shots }


selectNext : Model -> Model
selectNext model =
    { model | selected = firstEmpty model }


{-| The same arrows, scored by other rules.
-}
rescore : Rules -> Model -> Model
rescore rules model =
    fromPlaced rules model.quivers model.next model.limit (placed model)


{-| The placed arrow that is selected, with its number.
-}
selectedArrow : Model -> Maybe ( Int, ArrowType )
selectedArrow model =
    model.selected
        |> Maybe.andThen (\index -> Maybe.map (\shot -> ( index, shot.arrowType )) (Dict.get index model.shots))


{-| Select a placed arrow, or go back to the next one if it already is.
-}
selectArrow : Int -> Model -> Model
selectArrow index model =
    if model.selected /= Just index && Dict.member index model.shots then
        { model | selected = Just index }

    else
        selectNext model


{-| Change the type of the selected arrow if it is placed, and otherwise of the
ones still to be placed.
-}
chooseArrow : Rules -> ArrowType -> Model -> Model
chooseArrow rules arrow model =
    case selectedArrow model of
        Just ( index, previous ) ->
            let
                others =
                    { model | shots = Dict.remove index model.shots }

                change shot =
                    toShot rules
                        arrow
                        (if arrow == previous then
                            shot.single

                         else
                            List.head (upcoming others arrow)
                        )
                        shot.arrow.pos
            in
            selectNext { model | shots = Dict.update index (Maybe.map change) model.shots }

        Nothing ->
            { model | next = arrow }


useForAll : Rules -> ArrowType -> Model -> Model
useForAll rules arrow model =
    let
        before =
            placed model
    in
    SingleArrow.assign (quiverOf model arrow) (List.map .single before)
        |> List.map2 (\{ pos } single -> Placed pos arrow single) before
        |> fromPlaced rules model.quivers arrow model.limit


withQuivers : List Quiver -> Model -> Model
withQuivers quivers model =
    { model | quivers = quivers }


quiverOf : Model -> ArrowType -> List Tag
quiverOf model arrow =
    List.filter (\quiver -> quiver.arrow == arrow) model.quivers
        |> List.concatMap .singles


{-| The numbered arrows of this type that are not placed yet.
-}
upcoming : Model -> ArrowType -> List Tag
upcoming model arrow =
    SingleArrow.unused (quiverOf model arrow) (List.map .single (Dict.values model.shots))


{-| The numbered arrow for every place in the end. Those that are not placed yet
are what they are assumed to be.
-}
singles : Model -> List (Maybe Tag)
singles model =
    List.range 1 (Maybe.withDefault (Dict.size model.shots + 1) model.limit)
        |> List.foldl
            (\index ( left, found ) ->
                case Dict.get index model.shots of
                    Just shot ->
                        ( left, found ++ [ shot.single ] )

                    Nothing ->
                        ( List.drop 1 left, found ++ [ List.head left ] )
            )
            ( upcoming model model.next, [] )
        |> Tuple.second


{-| What the selected arrow could be, with what it is now.
-}
singleChoices : Model -> Maybe ( Maybe Tag, List Tag )
singleChoices model =
    model.selected
        |> Maybe.andThen (\index -> Dict.get index model.shots)
        |> Maybe.andThen
            (\shot ->
                case quiverOf model shot.arrowType of
                    [] ->
                        Nothing

                    quiver ->
                        -- It may have been put out of use since.
                        case shot.single of
                            Just single ->
                                if List.any (\tag -> tag.id == single.id) quiver then
                                    Just ( shot.single, quiver )

                                else
                                    Just ( shot.single, single :: quiver )

                            Nothing ->
                                Just ( Nothing, quiver )
            )


{-| Tell which one the selected arrow is. If another arrow of the end was that
one, they swap.
-}
chooseSingle : Maybe Tag -> Model -> Model
chooseSingle single model =
    case model.selected |> Maybe.andThen (\index -> Maybe.map (Tuple.pair index) (Dict.get index model.shots)) of
        Just ( selected, before ) ->
            let
                change index shot =
                    if index == selected then
                        { shot | single = single }

                    else if single /= Nothing && Maybe.map .id shot.single == Maybe.map .id single then
                        { shot | single = before.single }

                    else
                        shot
            in
            selectNext { model | shots = Dict.map change model.shots }

        Nothing ->
            model


{-| Take away the selected arrow, or the last one if the selected one is still
to be placed.
-}
removeArrow : Rules -> Model -> Model
removeArrow rules model =
    let
        last =
            List.maximum (Dict.keys model.shots)

        index =
            case model.selected of
                Just selected ->
                    if Dict.member selected model.shots then
                        Just selected

                    else
                        last

                Nothing ->
                    last
    in
    case index of
        Just number ->
            rescore rules { model | shots = Dict.remove number model.shots }

        Nothing ->
            model


isDragging : Model -> Bool
isDragging model =
    model.drag /= Nothing || model.press /= Nothing



-- Update


{-| All positions are in page coordinates.

Every touch message waits for the target to be located, so that they are
handled in the order they happened.

-}
type Msg
    = PressedTarget FloatPosition
    | PressedArrow Int FloatPosition
    | Dragged FloatPosition
    | Released
    | PlacedShot FloatPosition (Result Dom.Error Dom.Element)
    | MovedShot Drag FloatPosition (Result Dom.Error Dom.Element)
    | TouchStarted FloatPosition
    | TouchMoved FloatPosition
    | TouchEnded Bool
    | TouchCancelled
    | GrabbedNearest FloatPosition (Result Dom.Error Dom.Element)
    | LiftedTouch Bool (Result Dom.Error Dom.Element)
    | DroppedTouch
    | TouchedTarget FloatPosition
    | StartedPress FloatPosition
    | FollowedTouch FloatPosition (Result Dom.Error Dom.Element)
    | WaitedForHold Int
    | HeldTouch Int (Result Dom.Error Dom.Element)
    | IgnoredMenu


update : Rules -> Msg -> Model -> ( Model, Cmd Msg )
update rules msg model =
    case msg of
        PressedTarget pos ->
            ( model, locateTarget rules (PlacedShot pos) )

        PressedArrow index pos ->
            ( { model
                | selected = Just index
                , drag = startDrag False index pos model
              }
            , Cmd.none
            )

        Dragged pos ->
            case model.drag of
                Just drag ->
                    if drag.moved || Target.distance drag.start pos > drag.threshold then
                        ( { model
                            | drag = Just { drag | moved = True }
                            , selected = Just drag.index
                          }
                        , locateTarget rules (MovedShot drag pos)
                        )

                    else
                        ( model, Cmd.none )

                Nothing ->
                    ( model, Cmd.none )

        Released ->
            case model.drag of
                Just drag ->
                    ( { model
                        | drag = Nothing
                        , selected =
                            if drag.moved || drag.wasSelected then
                                firstEmpty model

                            else
                                model.selected
                      }
                    , Cmd.none
                    )

                Nothing ->
                    ( model, Cmd.none )

        PlacedShot pos (Ok target) ->
            ( placeShot rules pos target model, Cmd.none )

        PlacedShot _ (Err _) ->
            ( model, Cmd.none )

        MovedShot drag pos (Ok target) ->
            let
                from =
                    toTarget rules target drag.start

                to =
                    toTarget rules target pos

                point =
                    { x = drag.origin.x + to.x - from.x
                    , y = drag.origin.y + to.y - from.y
                    }
            in
            ( setShot rules
                drag.index
                point
                { model
                    | lens =
                        if drag.byTouch && model.drag /= Nothing then
                            lensAt rules target pos point

                        else
                            Nothing
                }
            , Cmd.none
            )

        MovedShot _ _ (Err _) ->
            ( model, Cmd.none )

        TouchStarted pos ->
            ( model, locateTarget rules (GrabbedNearest pos) )

        TouchMoved pos ->
            ( model, locateTarget rules (FollowedTouch pos) )

        TouchEnded prevented ->
            ( model, locateTarget rules (LiftedTouch prevented) )

        TouchCancelled ->
            ( model, locateTarget rules (\_ -> DroppedTouch) )

        GrabbedNearest pos (Ok target) ->
            ( { model
                | drag =
                    nearestArrow (toTarget rules target pos) model
                        |> Maybe.andThen (\index -> startDrag True index pos model)
                , press = Nothing
                , touchId = model.touchId + 1
              }
            , waitForHold
                (if firstEmpty model == Nothing then
                    holdTime

                 else
                    holdTimeBesideArrow
                )
                (model.touchId + 1)
            )

        GrabbedNearest _ (Err _) ->
            ( model, Cmd.none )

        LiftedTouch prevented result ->
            let
                lifted =
                    { model | drag = Nothing, press = Nothing, lens = Nothing }
            in
            case ( model.press, model.drag ) of
                ( Just press, _ ) ->
                    ( liftPress rules prevented press result lifted, Cmd.none )

                ( Nothing, Just drag ) ->
                    ( liftTouch rules drag result lifted, Cmd.none )

                ( Nothing, Nothing ) ->
                    ( model, Cmd.none )

        TouchedTarget pos ->
            ( model, locateTarget rules (\_ -> StartedPress pos) )

        StartedPress pos ->
            ( { model
                | press = Just { start = pos, pos = pos, aiming = False, native = True }
                , drag = Nothing
                , touchId = model.touchId + 1
              }
            , waitForHold holdTime (model.touchId + 1)
            )

        FollowedTouch pos result ->
            case ( model.press, result ) of
                ( Just press, Ok target ) ->
                    if press.aiming then
                        ( aim rules target { press | pos = pos } model, Cmd.none )

                    else if Target.distance press.start pos > touchThreshold then
                        ( { model | press = Nothing }, Cmd.none )

                    else
                        ( { model | press = Just { press | pos = pos } }, Cmd.none )

                ( Just _, Err _ ) ->
                    ( model, Cmd.none )

                ( Nothing, _ ) ->
                    update rules (Dragged pos) model

        WaitedForHold touchId ->
            ( model, locateTarget rules (HeldTouch touchId) )

        HeldTouch touchId (Ok target) ->
            if touchId == model.touchId then
                ( holdTouch rules target model, Cmd.none )

            else
                ( model, Cmd.none )

        HeldTouch _ (Err _) ->
            ( model, Cmd.none )

        IgnoredMenu ->
            ( model, Cmd.none )

        DroppedTouch ->
            case model.drag of
                Just drag ->
                    ( { model
                        | drag = Nothing
                        , press = Nothing
                        , lens = Nothing
                        , selected =
                            if drag.moved then
                                firstEmpty model

                            else
                                model.selected
                      }
                    , Cmd.none
                    )

                Nothing ->
                    ( { model | press = Nothing, lens = Nothing }, Cmd.none )


mouseThreshold : Float
mouseThreshold =
    3


touchThreshold : Float
touchThreshold =
    8


{-| How long a finger must stay put before it is aiming, in milliseconds. Long
enough to start a swipe first.
-}
holdTime : Float
holdTime =
    120


{-| Beside a placed arrow a hold aims the next one, and a slide drags the placed
one. This leaves time to start sliding gently.
-}
holdTimeBesideArrow : Float
holdTimeBesideArrow =
    200


waitForHold : Float -> Int -> Cmd Msg
waitForHold time touchId =
    Task.perform (\_ -> WaitedForHold touchId) (Process.sleep time)


{-| Holding aims the next arrow, also close to one that is already there. Once
the end is full it is that arrow that can be moved.
-}
holdTouch : Rules -> Dom.Element -> Model -> Model
holdTouch rules target model =
    case ( model.press, model.drag ) of
        ( Just press, _ ) ->
            if model.selected == Nothing then
                model

            else
                aim rules target { press | aiming = True } model

        ( Nothing, Just drag ) ->
            if drag.moved || not drag.byTouch then
                model

            else if firstEmpty model /= Nothing then
                aim rules
                    target
                    { start = drag.start, pos = drag.start, aiming = True, native = False }
                    { model | drag = Nothing }

            else
                { model | lens = lensAt rules target drag.start drag.origin }

        ( Nothing, Nothing ) ->
            model


aim : Rules -> Dom.Element -> Press -> Model -> Model
aim rules target press model =
    { model
        | press = Just press
        , lens = lensAt rules target press.pos (toTarget rules target press.pos)
    }


{-| The finger is in page coordinates, the point to magnify is on the target.
There is nothing to magnify off the edge of the target.
-}
lensAt : Rules -> Dom.Element -> FloatPosition -> FloatPosition -> Maybe Lens
lensAt rules target finger point =
    if onTarget rules point then
        Just
            { finger = toTarget rules target finger
            , point = point
            , top = (toTarget rules target { x = 0, y = max target.element.y target.viewport.y }).y
            , pixel = (Target.viewBox rules.face).width / target.element.width
            }

    else
        Nothing


onTarget : Rules -> FloatPosition -> Bool
onTarget rules pos =
    let
        box =
            Target.viewBox rules.face
    in
    (pos.x >= box.left)
        && (pos.x <= box.left + box.width)
        && (pos.y >= box.top)
        && (pos.y <= box.top + box.height)


{-| Lifting off the edge of the target places nothing. If the browser was not
stopped from following up with mouse events, those place the arrow.
-}
liftPress : Rules -> Bool -> Press -> Result Dom.Error Dom.Element -> Model -> Model
liftPress rules prevented press result model =
    case result of
        Ok target ->
            if press.aiming && (prevented || not press.native) && onTarget rules (toTarget rules target press.pos) then
                placeShot rules press.pos target model

            else
                model

        Err _ ->
            model


startDrag : Bool -> Int -> FloatPosition -> Model -> Maybe Drag
startDrag byTouch index pos model =
    Dict.get index model.shots
        |> Maybe.map
            (\shot ->
                { index = index
                , start = pos
                , origin = shot.arrow.pos
                , threshold =
                    if byTouch then
                        touchThreshold

                    else
                        mouseThreshold
                , moved = False
                , wasSelected = model.selected == Just index
                , byTouch = byTouch
                }
            )


{-| A tap near an arrow places the next one if there are any left, since arrows
often land close together. Once the end is full it selects or deselects.
-}
liftTouch : Rules -> Drag -> Result Dom.Error Dom.Element -> Model -> Model
liftTouch rules drag result model =
    if drag.moved then
        { model | selected = firstEmpty model }

    else
        case ( firstEmpty model, result ) of
            ( Just _, Ok target ) ->
                placeShot rules drag.start target model

            ( Just _, Err _ ) ->
                model

            ( Nothing, _ ) ->
                { model
                    | selected =
                        if drag.wasSelected then
                            Nothing

                        else
                            Just drag.index
                }


nearestArrow : FloatPosition -> Model -> Maybe Int
nearestArrow pos model =
    Dict.toList model.shots
        |> List.sortBy (\( _, shot ) -> Target.distance pos shot.arrow.pos)
        |> List.head
        |> Maybe.map Tuple.first


locateTarget : Rules -> (Result Dom.Error Dom.Element -> Msg) -> Cmd Msg
locateTarget rules toMsg =
    Task.attempt toMsg (Dom.getElement (Target.elementId rules.face))


toTarget : Rules -> Dom.Element -> FloatPosition -> FloatPosition
toTarget rules { element } pos =
    Target.pageToTargetCoordinates element (Target.viewBox rules.face) pos


{-| Put the selected arrow here, then move on to the next empty one.
-}
placeShot : Rules -> FloatPosition -> Dom.Element -> Model -> Model
placeShot rules pos target model =
    case model.selected of
        Just index ->
            let
                changed =
                    setShot rules index (toTarget rules target pos) model
            in
            case firstEmpty changed of
                Just empty ->
                    { changed | selected = Just empty }

                Nothing ->
                    changed

        Nothing ->
            model


{-| The position is in target units. An arrow that is moved stays the same.
-}
setShot : Rules -> Int -> FloatPosition -> Model -> Model
setShot rules index pos model =
    let
        shot =
            case Dict.get index model.shots of
                Just { arrowType, single } ->
                    toShot rules arrowType single pos

                Nothing ->
                    toShot rules model.next (List.head (upcoming model model.next)) pos
    in
    { model | shots = Dict.insert index shot model.shots }


toShot : Rules -> ArrowType -> Maybe Tag -> FloatPosition -> Shot
toShot rules arrowType single pos =
    let
        { arrow, score } =
            Target.scoreArrow rules (Target.place rules pos arrowType)
    in
    Shot arrow score arrowType single



-- Subscriptions


subscriptions : Model -> Sub Msg
subscriptions model =
    case model.drag of
        Just _ ->
            Sub.batch
                [ Browser.Events.onMouseMove (Decode.map Dragged pagePosition)
                , Browser.Events.onMouseUp (Decode.succeed Released)
                ]

        Nothing ->
            Sub.none


pagePosition : Decode.Decoder FloatPosition
pagePosition =
    Decode.map2 FloatPosition
        (Decode.field "pageX" Decode.float)
        (Decode.field "pageY" Decode.float)


touchPosition : Decode.Decoder FloatPosition
touchPosition =
    Decode.at [ "touches", "0" ] pagePosition



-- View


{-| Svg drawn on top of the target: a transparent click area, a finger sized
touch area around each arrow, then the arrows with the selected one on top.

Touch events keep going to the element the touch started on, so moves and ends
are handled by the group around everything. That element must stay on the page,
so an arrow being aimed is drawn last and only added to the end when it is
placed.

-}
overlay : Bool -> Rules -> Model -> List (Svg Msg)
overlay showLabels rules model =
    let
        aiming =
            Maybe.map .aiming model.press == Just True

        aimed =
            if aiming then
                Maybe.map .point model.lens

            else
                Nothing

        -- An arrow that is already placed moves along with the aim.
        shots =
            case ( aimed, model.selected ) of
                ( Just point, Just index ) ->
                    Dict.update index (Maybe.map (\shot -> toShot rules shot.arrowType shot.single point)) model.shots

                _ ->
                    model.shots

        newArrow =
            case ( aimed, firstEmpty model ) of
                ( Just point, Just _ ) ->
                    [ toShot rules model.next (List.head (upcoming model model.next)) point ]

                _ ->
                    []

        -- The one that follows the finger or mouse.
        movingIndex =
            case ( aimed, model.drag ) of
                ( Just _, _ ) ->
                    model.selected

                ( Nothing, Just { index, moved } ) ->
                    if moved then
                        Just index

                    else
                        Nothing

                ( Nothing, Nothing ) ->
                    Nothing

        ( movingShots, stillShots ) =
            Dict.toList shots
                |> List.partition (\( index, _ ) -> movingIndex == Just index)
                |> Tuple.mapBoth (List.map Tuple.second) (List.map Tuple.second)

        labels =
            if showLabels then
                ArrowLabels.view (Target.viewBox rules.face)
                    { still = List.map toItem stillShots
                    , moving = List.map toItem (movingShots ++ newArrow)
                    }

            else
                []

        aimedTag =
            if showLabels then
                List.head (List.filterMap .single (movingShots ++ newArrow))

            else
                Nothing

        toItem shot =
            { arrow = shot.arrow, single = shot.single }

        ( selected, others ) =
            Dict.toList shots
                |> List.partition (\( index, _ ) -> model.selected == Just index)
    in
    [ Svg.g
        [ Svg.Events.on "touchstart" secondTouch
        , Svg.Events.preventDefaultOn "touchmove"
            (Decode.map (\pos -> ( TouchMoved pos, aiming )) touchPosition)
        , Svg.Events.preventDefaultOn "touchend" (Decode.succeed ( TouchEnded aiming, aiming ))
        , Svg.Events.preventDefaultOn "contextmenu" <|
            if isDragging model then
                Decode.succeed ( IgnoredMenu, True )

            else
                Decode.fail "Not touching"
        , Svg.Events.on "touchcancel" (Decode.succeed TouchCancelled)
        ]
        (clickArea
            :: labels
            ++ List.map touchArea (Dict.values shots)
            ++ List.map (arrowView False) others
            ++ List.map (arrowView True) selected
            ++ List.map (drawShot [ SvgAttr.pointerEvents "none" ] True) newArrow
            ++ (Maybe.map (lensView rules (Dict.values shots ++ newArrow) aimedTag) model.lens
                    |> Maybe.map List.singleton
                    |> Maybe.withDefault []
               )
        )
    ]


{-| Two fingers are for zooming the page.
-}
secondTouch : Decode.Decoder Msg
secondTouch =
    Decode.map (\_ -> TouchCancelled) (Decode.at [ "touches", "1" ] pagePosition)


{-| The target and arrows again, magnified in a circle clear of the finger. That
is above it, sliding round to the side where there is no room above.
-}
lensView : Rules -> List Shot -> Maybe Tag -> Lens -> Svg Msg
lensView rules arrows aimedTag { finger, point, top, pixel } =
    let
        box =
            Target.viewBox rules.face

        radius =
            60 * pixel

        reach =
            110 * pixel

        y =
            max (top + radius) (finger.y - reach)

        aside =
            sqrt (max 0 (reach ^ 2 - (finger.y - y) ^ 2))

        x =
            (if finger.x < 0 then
                finger.x + aside

             else
                finger.x - aside
            )
                |> clamp (box.left + radius) (box.left + box.width - radius)

        circle attributes =
            Svg.circle
                (SvgAttr.cx (String.fromFloat x)
                    :: SvgAttr.cy (String.fromFloat y)
                    :: SvgAttr.r (String.fromFloat radius)
                    :: attributes
                )
                []

        translate dx dy =
            "translate(" ++ String.fromFloat dx ++ ", " ++ String.fromFloat dy ++ ")"
    in
    Svg.g [ SvgAttr.id "Lens", SvgAttr.pointerEvents "none" ]
        [ Svg.clipPath [ SvgAttr.id "LensEdge" ] [ circle [] ]
        , circle [ SvgAttr.fill "white" ]
        , Svg.g [ SvgAttr.clipPath "url(#LensEdge)" ]
            [ Svg.g [ SvgAttr.transform (translate x y ++ " scale(3) " ++ translate -point.x -point.y) ]
                (Target.view rules.face :: List.map (drawShot [] False) arrows)
            ]
        , circle
            [ SvgAttr.fill "none"
            , SvgAttr.stroke "#555"
            , SvgAttr.strokeWidth (String.fromFloat (3 * pixel))
            ]

        -- On the edge, where it covers none of what is magnified.
        , case aimedTag of
            Just tag ->
                ArrowLabels.badge (7 * pixel) (FloatPosition x (y + radius)) tag

            Nothing ->
                Svg.text ""
        ]


clickArea : Svg Msg
clickArea =
    Svg.rect
        [ SvgAttr.x "-50%"
        , SvgAttr.y "-50%"
        , SvgAttr.width "100%"
        , SvgAttr.height "100%"
        , SvgAttr.fillOpacity "0"
        , onPress PressedTarget
        , Svg.Events.on "touchstart" (Decode.map TouchedTarget touchPosition)
        ]
        []


{-| Arrows are only a few pixels wide on a phone. The mouse is precise enough
without this, so for the mouse it acts like the rest of the target.
-}
touchArea : Shot -> Svg Msg
touchArea { arrow } =
    Svg.circle
        [ SvgAttr.cx (String.fromFloat arrow.pos.x)
        , SvgAttr.cy (String.fromFloat arrow.pos.y)
        , SvgAttr.r "5"
        , SvgAttr.fillOpacity "0"
        , onPress PressedTarget
        , onTouchStart
        ]
        []


arrowView : Bool -> ( Int, Shot ) -> Svg Msg
arrowView selected ( index, shot ) =
    drawShot [ onPress (PressedArrow index), onTouchStart ] selected shot


drawShot : List (Svg.Attribute Msg) -> Bool -> Shot -> Svg Msg
drawShot attributes selected shot =
    Arrow.arrow attributes { selected = selected, color = Maybe.andThen .color shot.single } shot.arrow


{-| preventDefault stops the browser selecting page text during a drag.
-}
onPress : (FloatPosition -> Msg) -> Svg.Attribute Msg
onPress toMsg =
    Svg.Events.preventDefaultOn "mousedown"
        (Decode.map (\pos -> ( toMsg pos, True )) pagePosition)


{-| preventDefault stops the page scrolling, and stops the browser following up
with mouse events. Touches elsewhere on the target are left alone until they are
held, so swiping scrolls and a tap arrives as a mousedown.
-}
onTouchStart : Svg.Attribute Msg
onTouchStart =
    Svg.Events.preventDefaultOn "touchstart"
        (Decode.map (\pos -> ( TouchStarted pos, True )) touchPosition)


{-| The score of each arrow of the end, or Nothing for one still to be placed.
Without a limit there is always room for one more.
-}
scores : Model -> List (Maybe Score)
scores model =
    List.range 1 (Maybe.withDefault (Dict.size model.shots + 1) model.limit)
        |> List.map (\index -> Maybe.map .score (Dict.get index model.shots))
