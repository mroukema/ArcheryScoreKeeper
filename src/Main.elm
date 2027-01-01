module Main exposing (main)

import Browser
import Browser.Dom as Dom
import Browser.Events exposing (onResize)
import CurrentEnd
import Dict exposing (Dict)
import Element exposing (Element, fill, height, px, rgba255, text, width)
import Element.Background as Background
import Element.Font as Font
import Element.Input as Input
import Html exposing (Html)
import Html.Attributes as HtmlAttr
import Svg exposing (svg)
import Svg.Attributes as SvgAttr
import Target exposing (fieldTargetElement, tenRingTargetElement)
import Task



-- Init


main : Program () Model Msg
main =
    Browser.element
        { init = init
        , subscriptions = subscriptions
        , update = update
        , view = view
        }


init : () -> ( Model, Cmd Msg )
init _ =
    ( initialModel, getViewport )



-- Model


type Msg
    = NoOp
    | WindowResize Int Int
    | ViewportResult Dom.Viewport
    | CurrentEndMsg CurrentEnd.Msg
    | FinishedEnd


type alias Model =
    { viewport : Maybe Dom.Viewport
    , currentEnd : CurrentEnd.Model
    , scorecard : Scorecard
    }


initialModel : Model
initialModel =
    Model
        Nothing
        (CurrentEnd.init arrowsPerEnd)
        Dict.empty


arrowsPerEnd : Int
arrowsPerEnd =
    3


type alias Score =
    { label : String
    , value : Int
    }


type alias Scorecard =
    Dict Int End


type alias End =
    Dict Int Score



-- Update


update msg model =
    case msg of
        WindowResize x y ->
            ( model, getViewport )

        ViewportResult viewport ->
            ( { model | viewport = Just viewport }, Cmd.none )

        CurrentEndMsg currentEndMsg ->
            let
                ( currentEnd, cmd ) =
                    CurrentEnd.update currentEndMsg model.currentEnd
            in
            ( { model | currentEnd = currentEnd }, Cmd.map CurrentEndMsg cmd )

        FinishedEnd ->
            case CurrentEnd.scores model.currentEnd of
                Just scores ->
                    ( { model
                        | scorecard = addEnd scores model.scorecard
                        , currentEnd = CurrentEnd.init arrowsPerEnd
                      }
                    , Cmd.none
                    )

                Nothing ->
                    ( model, Cmd.none )

        NoOp ->
            ( model, Cmd.none )


getViewport =
    Task.perform ViewportResult Dom.getViewport


addEnd : List Score -> Scorecard -> Scorecard
addEnd scores scorecard =
    Dict.insert (Dict.size scorecard + 1) (endFromScores scores) scorecard


endTotal : End -> Int
endTotal end =
    Dict.values end
        |> List.map .value
        |> List.sum


endFromScores : List Score -> End
endFromScores scores =
    let
        scoreIndices =
            List.range 1 <| List.length scores
    in
    scores
        |> List.map2 Tuple.pair scoreIndices
        |> Dict.fromList



-- Subscriptions


subscriptions model =
    Sub.batch
        [ onResize WindowResize
        , Sub.map CurrentEndMsg (CurrentEnd.subscriptions model.currentEnd)
        ]

--  View


view : Model -> Html Msg
view model =
    Element.layout []
        (Element.column []
            [ tenRingTargetElement model (CurrentEnd.overlay model.currentEnd)
                |> Element.map CurrentEndMsg
            , CurrentEnd.summary model.currentEnd
            , finishEndButton model.currentEnd
            , Element.el [ Element.spacing 12 ] <| text "Scorecard"
            , targetScorecard model.scorecard
            , fieldTargetElement model []
            ])


finishEndButton : CurrentEnd.Model -> Element Msg
finishEndButton currentEnd =
    case CurrentEnd.scores currentEnd of
        Just _ ->
            Input.button
                [ Background.color <| rgba255 180 212 212 0.7
                , Element.padding 12
                ]
                { onPress = Just FinishedEnd
                , label = text "Save End"
                }

        Nothing ->
            Element.none


targetScorecard : Scorecard -> Element msg
targetScorecard ends =
    let
        total =
            Dict.values ends
                |> List.map endTotal
                |> List.sum
    in
    Element.column [ Element.spacing 6 ]
        (List.map renderScoringEnd (Dict.toList ends)
            ++ [ text ("Total " ++ String.fromInt total) ]
        )


renderScoringEnd ( index, scores ) =
    let
        endNumber =
            "#"
                ++ String.fromInt index
                |> text
                |> Element.el []

        endScores =
            scores
                |> Dict.toList
                |> List.map renderScores
    in
    (endNumber :: endScores ++ [ text ("= " ++ String.fromInt (endTotal scores)) ])
        |> Element.row
            [ Background.color <| rgba255 180 212 212 0.7
            , Element.spacing 12
            ]


renderScores ( _, score ) =
    Element.el [] <| text score.label
