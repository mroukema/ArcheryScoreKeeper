module FormatForm exposing (Model, Msg, blank, fromFormat, toFormat, update, view)

{-| The form to put together a prescribed round.
-}

import ArrowType exposing (ArrowType)
import DistanceField
import Element exposing (Element, alignRight, column, el, fill, none, paragraph, px, row, spacing, text, width, wrappedRow)
import Element.Font as Font
import Element.Input as Input
import Element.Region as Region
import Format exposing (ArrowRule(..), Format, Stage)
import Target exposing (Rules)
import Ui


{-| One part is `open` to be changed, the others are only summed up.
-}
type alias Model =
    { name : String
    , parts : List Part
    , open : Int
    , arrowRule : ArrowRule
    }


{-| A stage with its numbers as typed. The distance in the rules is not used.
-}
type alias Part =
    { rules : Rules
    , distance : DistanceField.Model
    , ends : String
    , arrows : String
    }


type Msg
    = Named String
    | Opened Int
    | Changed Part
    | Added
    | Removed
    | MovedUp
    | ChoseArrowRule ArrowRule


blank : Model
blank =
    { name = ""
    , parts =
        [ { rules = Target.defaultRules
          , distance = DistanceField.fromDistance Nothing
          , ends = "10"
          , arrows = "3"
          }
        ]
    , open = 0
    , arrowRule = AnyArrows
    }


fromFormat : Format -> Model
fromFormat format =
    { name = format.name
    , parts =
        List.map
            (\stage ->
                { rules = stage.rules
                , distance = DistanceField.fromDistance stage.rules.distance
                , ends = String.fromInt stage.ends
                , arrows = String.fromInt stage.arrows
                }
            )
            format.stages
    , open = 0
    , arrowRule = format.arrowRule
    }


update : Msg -> Model -> Model
update msg model =
    let
        before =
            List.take model.open model.parts

        openPart =
            List.take 1 (List.drop model.open model.parts)

        after =
            List.drop (model.open + 1) model.parts
    in
    case msg of
        Named name ->
            { model | name = name }

        ChoseArrowRule rule ->
            { model | arrowRule = rule }

        Opened index ->
            { model | open = index }

        Changed part ->
            { model | parts = before ++ part :: after }

        Added ->
            -- Usually only one or two things differ from the part before it.
            { model
                | parts = model.parts ++ List.take 1 (List.reverse model.parts)
                , open = List.length model.parts
            }

        Removed ->
            if List.length model.parts > 1 then
                { model | parts = before ++ after, open = min model.open (List.length model.parts - 2) }

            else
                model

        MovedUp ->
            if model.open > 0 then
                { model
                    | parts = List.take (model.open - 1) model.parts ++ openPart ++ List.drop (model.open - 1) before ++ after
                    , open = model.open - 1
                }

            else
                model


{-| The problem is what to tell the user.
-}
toFormat : Model -> Result String Format
toFormat model =
    let
        stages =
            List.filterMap toStage model.parts

        format =
            Format (String.trim model.name) stages model.arrowRule
    in
    if format.name == "" then
        Err "Give the round a name to save it."

    else if List.length stages < List.length model.parts then
        Err "Correct the numbers to save it."

    else if Format.endCount format > Format.maxEnds then
        Err ("A round can have up to " ++ String.fromInt Format.maxEnds ++ " ends. This one has " ++ String.fromInt (Format.endCount format) ++ ".")

    else
        Ok format


toStage : Part -> Maybe Stage
toStage part =
    let
        rules =
            part.rules
    in
    Maybe.map3 (\distance -> Stage { rules | distance = distance })
        (Result.toMaybe (DistanceField.toDistance part.distance))
        (number Format.maxEnds part.ends)
        (number Format.maxArrows part.arrows)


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


{-| The arrows are the ones to choose from, with the shooter's default first.
-}
view : List ArrowType -> Model -> Element Msg
view arrows model =
    let
        single =
            List.length model.parts == 1
    in
    column [ width fill, spacing 12 ]
        ([ Ui.card []
            [ Input.text Ui.inputStyle
                { onChange = Named
                , text = model.name
                , placeholder = Nothing
                , label = Input.labelAbove [ Font.semiBold ] (text "Name")
                }
            ]
         ]
            ++ List.indexedMap
                (\index part ->
                    if index == model.open then
                        openPartCard single index part

                    else
                        closedPartCard index part
                )
                model.parts
            ++ [ Ui.muted "For a mix of targets or distances, add more parts."
               , Ui.button Added "Add another part"
               , arrowRuleCard arrows model.arrowRule
               , Ui.muted <|
                    case toFormat model of
                        Ok format ->
                            "Maximum score " ++ String.fromInt (Format.maxScore format)

                        Err problem ->
                            problem
               ]
        )


arrowRuleCard : List ArrowType -> ArrowRule -> Element Msg
arrowRuleCard arrows rule =
    let
        ( only, choices ) =
            case rule of
                Only arrow ->
                    ( Just arrow
                    , if List.member arrow arrows then
                        arrows

                      else
                        -- Changed or deleted since the round was made.
                        arrow :: arrows
                    )

                _ ->
                    ( Nothing, arrows )
    in
    Ui.card []
        [ Ui.option "Type of arrows"
            [ Ui.choice (rule == AnyArrows) (ChoseArrowRule AnyArrows) "Any"
            , Ui.choice (rule == FixedOnceStarted) (ChoseArrowRule FixedOnceStarted) "Same all round"
            , Ui.choice (only /= Nothing)
                (ChoseArrowRule (Only (Maybe.withDefault (Maybe.withDefault ArrowType.standard (List.head arrows)) only)))
                "Only one type"
            ]
        , Ui.muted <|
            case rule of
                AnyArrows ->
                    "The shooter can change arrows during the round."

                FixedOnceStarted ->
                    "The shooter chooses, but cannot change after the first end."

                Only _ ->
                    "The round can only be shot with these arrows:"
        , if only == Nothing then
            none

          else
            wrappedRow [ width fill, spacing 8 ]
                (List.map (\arrow -> Ui.choice (only == Just arrow) (ChoseArrowRule (Only arrow)) (ArrowType.toString arrow)) choices)
        ]


partName : Int -> String
partName index =
    "Part " ++ String.fromInt (index + 1)


closedPartCard : Int -> Part -> Element Msg
closedPartCard index part =
    Ui.card []
        [ row [ width fill, spacing 12 ]
            [ column [ width fill, spacing 6 ]
                [ Ui.heading (partName index)
                , case toStage part of
                    Just stage ->
                        Ui.muted (Target.describe stage.rules ++ ", " ++ Format.arrowsPerEnd stage)

                    Nothing ->
                        paragraph [ Font.size 14, Font.color Ui.colors.danger ] [ text "Some numbers need correcting" ]
                ]
            , el [ alignRight ] (Ui.labelledButton ("Change " ++ partName index) (Opened index) "Change")
            ]
        ]


openPartCard : Bool -> Int -> Part -> Element Msg
openPartCard single index part =
    let
        rules =
            part.rules
    in
    Ui.card [ spacing 20 ]
        [ if single then
            none

          else
            Ui.heading (partName index)
        , Ui.option "Target"
            (List.map
                (\face -> Ui.choice (rules.face == face) (Changed { part | rules = { rules | face = face } }) (Target.faceName face))
                Target.faces
            )
        , column [ width fill, spacing 8 ]
            [ DistanceField.view (\distance -> Changed { part | distance = distance }) part.distance
            , Ui.muted "Leave it empty to choose the distance when shooting."
            ]
        , wrappedRow [ spacing 20 ]
            [ numberInput "Ends" Format.maxEnds (\ends -> Changed { part | ends = ends }) part.ends
            , numberInput "Arrows per end" Format.maxArrows (\arrows -> Changed { part | arrows = arrows }) part.arrows
            ]
        , Ui.xLineOption (\changed -> Changed { part | rules = changed }) rules
        , if single then
            none

          else
            row [ spacing 8 ]
                [ if index > 0 then
                    Ui.button MovedUp "Move up"

                  else
                    none
                , Ui.dangerButton Removed "Remove part"
                ]
        ]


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
            , Input.text (width (px 60) :: Ui.numberInputStyle)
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
