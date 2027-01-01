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
import Ports
import Scorecard exposing (End, Scorecard)
import Svg exposing (svg)
import Svg.Attributes as SvgAttr
import Target exposing (fieldTargetElement, tenRingTargetElement)
import Task
import Types exposing (Score)



-- Init


main : Program (Maybe String) Model Msg
main =
    Browser.element
        { init = init
        , subscriptions = subscriptions
        , update = update
        , view = view
        }


{-| The flags are what was saved on the last visit, if there is anything.
-}
init : Maybe String -> ( Model, Cmd Msg )
init flags =
    let
        saved =
            Scorecard.decode flags
    in
    ( { initialModel
        | scorecard = saved.scorecard
        , currentEnd = CurrentEnd.fromPositions arrowsPerEnd saved.currentEnd
      }
    , getViewport
    )



-- Model


type Msg
    = NoOp
    | WindowResize Int Int
    | ViewportResult Dom.Viewport
    | CurrentEndMsg CurrentEnd.Msg
    | FinishedEnd
    | OpenedEnd Int
    | CancelledEdit
    | AskedNewRound
    | CancelledNewRound
    | ConfirmedNewRound


type alias Model =
    { viewport : Maybe Dom.Viewport
    , currentEnd : CurrentEnd.Model
    , scorecard : Scorecard
    , confirmingNewRound : Bool
    , editing : Maybe Editing
    }


{-| While a saved end is open on the target, the end that was being shot waits
in `resume`.
-}
type alias Editing =
    { endNumber : Int
    , resume : CurrentEnd.Model
    }


initialModel : Model
initialModel =
    Model
        Nothing
        (CurrentEnd.init arrowsPerEnd)
        Dict.empty
        False
        Nothing


arrowsPerEnd : Int
arrowsPerEnd =
    3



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
            save (model.currentEnd /= currentEnd && not (CurrentEnd.isDragging currentEnd))
                ( { model | currentEnd = currentEnd }, Cmd.map CurrentEndMsg cmd )

        FinishedEnd ->
            case ( CurrentEnd.finished model.currentEnd, model.editing ) of
                ( Just shots, Just { endNumber, resume } ) ->
                    save True
                        ( { model
                            | scorecard = Dict.insert endNumber (Scorecard.endFromShots shots) model.scorecard
                            , currentEnd = resume
                            , editing = Nothing
                          }
                        , Cmd.none
                        )

                ( Just shots, Nothing ) ->
                    save True
                        ( { model
                            | scorecard = Scorecard.addEnd (Scorecard.endFromShots shots) model.scorecard
                            , currentEnd = CurrentEnd.init arrowsPerEnd
                          }
                        , Cmd.none
                        )

                ( Nothing, _ ) ->
                    ( model, Cmd.none )

        OpenedEnd endNumber ->
            case ( Dict.get endNumber model.scorecard |> Maybe.andThen Scorecard.positions, model.editing ) of
                ( Just positions, Nothing ) ->
                    ( { model
                        | currentEnd = CurrentEnd.fromPositions (List.length positions) positions
                        , editing = Just { endNumber = endNumber, resume = model.currentEnd }
                        , confirmingNewRound = False
                      }
                    , scrollToTarget
                    )

                _ ->
                    ( model, Cmd.none )

        CancelledEdit ->
            case model.editing of
                Just { resume } ->
                    ( { model | currentEnd = resume, editing = Nothing }, Cmd.none )

                Nothing ->
                    ( model, Cmd.none )

        AskedNewRound ->
            ( { model | confirmingNewRound = True }, Cmd.none )

        CancelledNewRound ->
            ( { model | confirmingNewRound = False }, Cmd.none )

        ConfirmedNewRound ->
            save True ( { initialModel | viewport = model.viewport }, Cmd.none )

        NoOp ->
            ( model, Cmd.none )


getViewport =
    Task.perform ViewportResult Dom.getViewport


{-| The target is at the top of the page.
-}
scrollToTarget : Cmd Msg
scrollToTarget =
    Task.perform (\_ -> NoOp) (Dom.setViewport 0 0)



-- Saving


{-| Store the scorecard and the arrows placed so far, if asked to. Changes to an
open saved end are not stored until they are saved.
-}
save : Bool -> ( Model, Cmd Msg ) -> ( Model, Cmd Msg )
save needed ( model, cmd ) =
    let
        currentEnd =
            Maybe.withDefault model.currentEnd (Maybe.map .resume model.editing)
    in
    if needed then
        ( model
        , Cmd.batch
            [ cmd
            , Ports.saveScorecard <|
                Scorecard.encode
                    { scorecard = model.scorecard
                    , currentEnd = CurrentEnd.positions currentEnd
                    }
            ]
        )

    else
        ( model, cmd )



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
            , CurrentEnd.summary (currentEndTitle model) model.currentEnd
            , currentEndControls model
            , Element.el [ Element.spacing 12 ] <| text "Scorecard"
            , targetScorecard model
            , newRoundControls model
            , fieldTargetElement model []
            ])


currentEndTitle : Model -> String
currentEndTitle model =
    case model.editing of
        Just { endNumber } ->
            "Editing #" ++ String.fromInt endNumber

        Nothing ->
            "Current End"


currentEndControls : Model -> Element Msg
currentEndControls model =
    case ( model.editing, CurrentEnd.finished model.currentEnd ) of
        ( Just _, _ ) ->
            Element.row [ Element.spacing 12 ]
                [ button FinishedEnd "Save Changes"
                , button CancelledEdit "Cancel"
                ]

        ( Nothing, Just _ ) ->
            button FinishedEnd "Save End"

        ( Nothing, Nothing ) ->
            Element.none


newRoundControls : Model -> Element Msg
newRoundControls model =
    if Dict.isEmpty model.scorecard || model.editing /= Nothing then
        Element.none

    else if model.confirmingNewRound then
        Element.row [ Element.spacing 12 ]
            [ text "Clear this scorecard?"
            , button ConfirmedNewRound "Clear"
            , button CancelledNewRound "Cancel"
            ]

    else
        button AskedNewRound "New Round"


button : Msg -> String -> Element Msg
button msg label =
    Input.button
        [ Background.color <| rgba255 180 212 212 0.7
        , Element.padding 12
        ]
        { onPress = Just msg
        , label = text label
        }


targetScorecard : Model -> Element Msg
targetScorecard model =
    Element.column [ Element.spacing 6 ]
        (List.map (renderScoringEnd model.editing) (Dict.toList model.scorecard)
            ++ [ text ("Total " ++ String.fromInt (Scorecard.total model.scorecard)) ]
        )


{-| Tapping an end opens it on the target, if it was saved with positions and no
other end is open.
-}
renderScoringEnd : Maybe Editing -> ( Int, End ) -> Element Msg
renderScoringEnd editing ( endNumber, end ) =
    let
        isOpen =
            Maybe.map .endNumber editing == Just endNumber

        canOpen =
            editing == Nothing && Scorecard.positions end /= Nothing

        cells =
            [ text ("#" ++ String.fromInt endNumber) ]
                ++ List.map (.score >> renderScore) end
                ++ [ text ("= " ++ String.fromInt (Scorecard.endTotal end)) ]

        attributes =
            [ Background.color <|
                if isOpen then
                    rgba255 255 229 82 0.7

                else
                    rgba255 180 212 212 0.7
            , Element.paddingXY 8 10
            ]
    in
    if canOpen then
        Input.button attributes
            { onPress = Just (OpenedEnd endNumber)
            , label =
                Element.row [ Element.spacing 12 ]
                    (cells ++ [ Element.el [ Font.underline ] (text "Edit") ])
            }

    else
        Element.row (Element.spacing 12 :: attributes) cells


renderScore : Score -> Element msg
renderScore score =
    Element.el [] <| text score.label
