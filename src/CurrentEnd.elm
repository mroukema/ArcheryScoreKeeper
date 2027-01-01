module CurrentEnd exposing (Model, Msg, finished, fromPositions, init, isDragging, overlay, positions, subscriptions, summary, update)

{-| The end currently being shot: placing, selecting and dragging arrows on the
target, and scoring them.
-}

import Arrow
import Browser.Dom as Dom
import Browser.Events
import Dict exposing (Dict)
import Element exposing (Element)
import Json.Decode as Decode
import Svg exposing (Svg)
import Svg.Attributes as SvgAttr
import Svg.Events
import Target exposing (Round)
import Task
import Types exposing (FloatPosition, Shot)



-- Model


type alias Model =
    { shots : Dict Int Shot
    , size : Int
    , selected : Maybe Int
    , drag : Maybe Drag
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
    }


init : Int -> Model
init size =
    { shots = Dict.empty
    , size = size
    , selected = Just 1
    , drag = Nothing
    }


firstEmpty : Model -> Maybe Int
firstEmpty model =
    List.range 1 model.size
        |> List.filter (\index -> not (Dict.member index model.shots))
        |> List.head


{-| The shots in shooting order, once every arrow has been placed.
-}
finished : Model -> Maybe (List Shot)
finished model =
    case firstEmpty model of
        Just _ ->
            Nothing

        Nothing ->
            Just (Dict.values model.shots)


{-| Where the arrows placed so far are on the target.
-}
positions : Model -> List FloatPosition
positions model =
    List.map (.arrow >> .pos) (Dict.values model.shots)


{-| An end with arrows already placed, ready for the next one if there is room.
-}
fromPositions : Round -> Int -> List FloatPosition -> Model
fromPositions round size placed =
    let
        model =
            List.take size placed
                |> List.indexedMap (\index pos -> ( index + 1, pos ))
                |> List.foldl (\( index, pos ) -> setShot round index pos) (init size)
    in
    { model | selected = firstEmpty model }


isDragging : Model -> Bool
isDragging model =
    model.drag /= Nothing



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
    | TouchEnded
    | TouchCancelled
    | GrabbedNearest FloatPosition (Result Dom.Error Dom.Element)
    | LiftedTouch (Result Dom.Error Dom.Element)
    | DroppedTouch


update : Round -> Msg -> Model -> ( Model, Cmd Msg )
update round msg model =
    case msg of
        PressedTarget pos ->
            ( model, locateTarget round (PlacedShot pos) )

        PressedArrow index pos ->
            ( { model
                | selected = Just index
                , drag = startDrag mouseThreshold index pos model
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
                        , locateTarget round (MovedShot drag pos)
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
            ( placeShot round pos target model, Cmd.none )

        PlacedShot _ (Err _) ->
            ( model, Cmd.none )

        MovedShot drag pos (Ok target) ->
            let
                from =
                    toTarget round target drag.start

                to =
                    toTarget round target pos
            in
            ( setShot round drag.index
                { x = drag.origin.x + to.x - from.x
                , y = drag.origin.y + to.y - from.y
                }
                model
            , Cmd.none
            )

        MovedShot _ _ (Err _) ->
            ( model, Cmd.none )

        TouchStarted pos ->
            ( model, locateTarget round (GrabbedNearest pos) )

        TouchMoved pos ->
            ( model, locateTarget round (\_ -> Dragged pos) )

        TouchEnded ->
            ( model, locateTarget round LiftedTouch )

        TouchCancelled ->
            ( model, locateTarget round (\_ -> DroppedTouch) )

        GrabbedNearest pos (Ok target) ->
            ( { model
                | drag =
                    nearestArrow (toTarget round target pos) model
                        |> Maybe.andThen (\index -> startDrag touchThreshold index pos model)
              }
            , Cmd.none
            )

        GrabbedNearest _ (Err _) ->
            ( model, Cmd.none )

        LiftedTouch result ->
            case model.drag of
                Just drag ->
                    ( liftTouch round drag result { model | drag = Nothing }, Cmd.none )

                Nothing ->
                    ( model, Cmd.none )

        DroppedTouch ->
            case model.drag of
                Just drag ->
                    ( { model
                        | drag = Nothing
                        , selected =
                            if drag.moved then
                                firstEmpty model

                            else
                                model.selected
                      }
                    , Cmd.none
                    )

                Nothing ->
                    ( model, Cmd.none )


mouseThreshold : Float
mouseThreshold =
    3


touchThreshold : Float
touchThreshold =
    8


startDrag : Float -> Int -> FloatPosition -> Model -> Maybe Drag
startDrag threshold index pos model =
    Dict.get index model.shots
        |> Maybe.map
            (\shot ->
                { index = index
                , start = pos
                , origin = shot.arrow.pos
                , threshold = threshold
                , moved = False
                , wasSelected = model.selected == Just index
                }
            )


{-| A tap near an arrow places the next one if there are any left, since arrows
often land close together. Once the end is full it selects or deselects.
-}
liftTouch : Round -> Drag -> Result Dom.Error Dom.Element -> Model -> Model
liftTouch round drag result model =
    if drag.moved then
        { model | selected = firstEmpty model }

    else
        case ( firstEmpty model, result ) of
            ( Just _, Ok target ) ->
                placeShot round drag.start target model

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


locateTarget : Round -> (Result Dom.Error Dom.Element -> Msg) -> Cmd Msg
locateTarget round toMsg =
    Task.attempt toMsg (Dom.getElement (Target.elementId round.face))


toTarget : Round -> Dom.Element -> FloatPosition -> FloatPosition
toTarget round { element } pos =
    Target.pageToTargetCoordinates element (Target.viewBox round.face) pos


{-| Put the selected arrow here, then move on to the next empty one.
-}
placeShot : Round -> FloatPosition -> Dom.Element -> Model -> Model
placeShot round pos target model =
    case model.selected of
        Just index ->
            let
                placed =
                    setShot round index (toTarget round target pos) model
            in
            case firstEmpty placed of
                Just empty ->
                    { placed | selected = Just empty }

                Nothing ->
                    placed

        Nothing ->
            model


{-| The position is in target units.
-}
setShot : Round -> Int -> FloatPosition -> Model -> Model
setShot round index pos model =
    let
        shot =
            Arrow.defaultArrow pos
                |> Target.scoreArrow round
    in
    { model | shots = Dict.insert index shot model.shots }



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
are handled by the group around everything.

-}
overlay : Model -> List (Svg Msg)
overlay model =
    let
        ( selected, others ) =
            Dict.toList model.shots
                |> List.partition (\( index, _ ) -> model.selected == Just index)
    in
    [ Svg.g
        [ Svg.Events.on "touchmove" (Decode.map TouchMoved touchPosition)
        , Svg.Events.on "touchend" (Decode.succeed TouchEnded)
        , Svg.Events.on "touchcancel" (Decode.succeed TouchCancelled)
        ]
        (clickArea
            :: List.map touchArea (Dict.values model.shots)
            ++ List.map (arrowView False) others
            ++ List.map (arrowView True) selected
        )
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
    Arrow.arrow [ onPress (PressedArrow index), onTouchStart ] selected shot.arrow


{-| preventDefault stops the browser selecting page text during a drag.
-}
onPress : (FloatPosition -> Msg) -> Svg.Attribute Msg
onPress toMsg =
    Svg.Events.preventDefaultOn "mousedown"
        (Decode.map (\pos -> ( toMsg pos, True )) pagePosition)


{-| preventDefault stops the page scrolling, and stops the browser following up
with mouse events. Touches elsewhere on the target are left alone, so swiping
scrolls and a tap arrives as a mousedown.
-}
onTouchStart : Svg.Attribute Msg
onTouchStart =
    Svg.Events.preventDefaultOn "touchstart"
        (Decode.map (\pos -> ( TouchStarted pos, True )) touchPosition)


summary : String -> Model -> Element msg
summary title model =
    let
        label index =
            Dict.get index model.shots
                |> Maybe.map (.score >> .label)
                |> Maybe.withDefault "-"

        total =
            Dict.values model.shots
                |> List.map (.score >> .value)
                |> List.sum
    in
    -- A wrapped row sticks out by half its spacing, which would make the page
    -- scroll sideways on a phone.
    Element.el [ Element.width Element.fill, Element.clip ] <|
        Element.wrappedRow [ Element.width Element.fill, Element.spacing 12 ]
            (Element.text title
                :: List.map (label >> Element.text) (List.range 1 model.size)
                ++ [ Element.text ("Total " ++ String.fromInt total) ]
            )
