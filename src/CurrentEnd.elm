module CurrentEnd exposing (Model, Msg, init, overlay, scores, subscriptions, summary, update)

{-| The end currently being shot: placing, selecting and dragging arrows on the
ten ring target, and scoring them.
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
import Target
import Task
import Types exposing (FloatPosition, Score, Shot)



-- Model


type alias Model =
    { shots : Dict Int Shot
    , size : Int
    , selected : Maybe Int
    , drag : Maybe Drag
    }


type alias Drag =
    { index : Int
    , start : FloatPosition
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


{-| The scores in shooting order, once every arrow has been placed.
-}
scores : Model -> Maybe (List Score)
scores model =
    case firstEmpty model of
        Just _ ->
            Nothing

        Nothing ->
            Just (List.map .score (Dict.values model.shots))



-- Update


{-| All positions are in page coordinates.
-}
type Msg
    = PressedTarget FloatPosition
    | PressedArrow Int FloatPosition
    | Dragged FloatPosition
    | Released
    | PlacedShot Int FloatPosition (Result Dom.Error Dom.Element)
    | MovedShot Int FloatPosition (Result Dom.Error Dom.Element)


update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    case msg of
        PressedTarget pos ->
            case model.selected of
                Just index ->
                    ( model, locateTarget (PlacedShot index pos) )

                Nothing ->
                    ( model, Cmd.none )

        PressedArrow index pos ->
            ( { model
                | selected = Just index
                , drag = Just (Drag index pos False (model.selected == Just index))
              }
            , Cmd.none
            )

        Dragged pos ->
            case model.drag of
                Just drag ->
                    if drag.moved || Target.distance drag.start pos > dragThreshold then
                        ( { model | drag = Just { drag | moved = True } }
                        , locateTarget (MovedShot drag.index pos)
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

        PlacedShot index pos (Ok target) ->
            let
                placed =
                    setShot index pos target model
            in
            ( { placed
                | selected =
                    case firstEmpty placed of
                        Just empty ->
                            Just empty

                        Nothing ->
                            placed.selected
              }
            , Cmd.none
            )

        MovedShot index pos (Ok target) ->
            ( setShot index pos target model, Cmd.none )

        PlacedShot _ _ (Err _) ->
            ( model, Cmd.none )

        MovedShot _ _ (Err _) ->
            ( model, Cmd.none )


{-| Pixels the mouse must travel before a press on an arrow becomes a drag.
-}
dragThreshold : Float
dragThreshold =
    3


locateTarget : (Result Dom.Error Dom.Element -> Msg) -> Cmd Msg
locateTarget toMsg =
    Task.attempt toMsg (Dom.getElement Target.tenRingTargetId)


setShot : Int -> FloatPosition -> Dom.Element -> Model -> Model
setShot index pos { element } model =
    let
        shot =
            pos
                |> Target.pageToTargetCoordinates element Target.tenRingTarget.viewBox
                |> Arrow.defaultArrow
                |> Target.scorePos Target.defaultScoringOptions Target.tenRingTarget.spec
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



-- View


{-| Svg drawn on top of the target: a transparent click area, then the arrows
with the selected one on top.
-}
overlay : Model -> List (Svg Msg)
overlay model =
    let
        ( selected, others ) =
            Dict.toList model.shots
                |> List.partition (\( index, _ ) -> model.selected == Just index)
    in
    clickArea
        :: List.map (arrowView False) others
        ++ List.map (arrowView True) selected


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


arrowView : Bool -> ( Int, Shot ) -> Svg Msg
arrowView selected ( index, shot ) =
    Arrow.arrow [ onPress (PressedArrow index) ] selected shot.arrow


{-| preventDefault stops the browser selecting page text during a drag.
-}
onPress : (FloatPosition -> Msg) -> Svg.Attribute Msg
onPress toMsg =
    Svg.Events.preventDefaultOn "mousedown"
        (Decode.map (\pos -> ( toMsg pos, True )) pagePosition)


summary : Model -> Element msg
summary model =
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
    Element.row [ Element.spacing 12 ]
        (Element.text "Current End"
            :: List.map (label >> Element.text) (List.range 1 model.size)
            ++ [ Element.text ("Total " ++ String.fromInt total) ]
        )
