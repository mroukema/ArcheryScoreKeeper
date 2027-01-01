module FormatForm exposing (Model, Msg, blank, fromFormat, toFormat, update, view)

{-| The form to put together a prescribed round.
-}

import Element exposing (Element, column, el, htmlAttribute, none, paddingXY, px, row, spacing, text, width, wrappedRow)
import Element.Border as Border
import Element.Font as Font
import Element.Input as Input
import Element.Region as Region
import Format exposing (Format)
import Html.Attributes as HtmlAttr
import Target exposing (Rules)
import Ui


{-| Numbers are kept as typed.
-}
type alias Model =
    { name : String
    , rules : Rules
    , ends : String
    , arrows : String
    }


type Msg
    = Named String
    | ChoseRules Rules
    | TypedEnds String
    | TypedArrows String


blank : Model
blank =
    { name = ""
    , rules = Target.defaultRules
    , ends = "10"
    , arrows = "3"
    }


fromFormat : Format -> Model
fromFormat format =
    { name = format.name
    , rules = format.rules
    , ends = String.fromInt format.ends
    , arrows = String.fromInt format.arrows
    }


update : Msg -> Model -> Model
update msg model =
    case msg of
        Named name ->
            { model | name = name }

        ChoseRules rules ->
            { model | rules = rules }

        TypedEnds ends ->
            { model | ends = ends }

        TypedArrows arrows ->
            { model | arrows = arrows }


{-| Nothing as long as something is missing or wrong.
-}
toFormat : Model -> Maybe Format
toFormat model =
    if String.trim model.name == "" then
        Nothing

    else
        Maybe.map2 (Format (String.trim model.name) model.rules)
            (number Format.maxEnds model.ends)
            (number Format.maxArrows model.arrows)


number : Int -> String -> Maybe Int
number most typed =
    String.toInt (String.trim typed)
        |> Maybe.andThen
            (\value ->
                if value >= 1 && value <= most then
                    Just value

                else
                    Nothing
            )


view : Model -> Element Msg
view model =
    let
        rules =
            model.rules
    in
    Ui.card [ spacing 20 ]
        [ Input.text inputStyle
            { onChange = Named
            , text = model.name
            , placeholder = Nothing
            , label = Input.labelAbove [ Font.semiBold ] (text "Name")
            }
        , Ui.option "Target"
            (List.map
                (\face -> Ui.choice (rules.face == face) (ChoseRules { rules | face = face }) (Target.faceName face))
                Target.faces
            )
        , wrappedRow [ spacing 20 ]
            [ numberInput "Ends" Format.maxEnds TypedEnds model.ends
            , numberInput "Arrows per end" Format.maxArrows TypedArrows model.arrows
            ]
        , Ui.xLineOption ChoseRules rules
        , Ui.muted <|
            case toFormat model of
                Just format ->
                    "Maximum score " ++ String.fromInt (Format.maxScore format)

                Nothing ->
                    if String.trim model.name == "" then
                        "Give the round a name to save it."

                    else
                        "Enter the number of ends and arrows to save it."
        ]


inputStyle : List (Element.Attribute msg)
inputStyle =
    [ Border.rounded 8, Border.color Ui.colors.line, paddingXY 12 12, Font.size 16 ]


numberInput : String -> Int -> (String -> Msg) -> String -> Element Msg
numberInput label most toMsg typed =
    let
        value =
            number most typed

        step by =
            toMsg (String.fromInt (clamp 1 most (Maybe.withDefault 1 value + by)))
    in
    column [ spacing 8 ]
        [ el [ Font.semiBold ] (text label)
        , row [ spacing 6 ]
            [ Ui.labelledButton ("Fewer: " ++ label) (step -1) "−"
            , Input.text
                (inputStyle
                    ++ [ width (px 60)
                       , Font.center
                       , htmlAttribute (HtmlAttr.attribute "inputmode" "numeric")
                       ]
                )
                { onChange = toMsg
                , text = typed
                , placeholder = Nothing
                , label = Input.labelHidden label
                }
            , Ui.labelledButton ("More: " ++ label) (step 1) "+"
            ]
        , if value == Nothing then
            el [ Font.size 14, Font.color Ui.colors.danger, Region.announce ]
                (text ("From 1 to " ++ String.fromInt most))

          else
            none
        ]
