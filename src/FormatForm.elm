module FormatForm exposing (Model, Msg, blank, fromFormat, toFormat, update, view)

{-| The form to put together a prescribed round.
-}

import ArrowPart exposing (PartType)
import ArrowRules exposing (ArrowRules)
import ArrowType
import Distance
import DistanceField
import Element exposing (Element, alignRight, column, el, fill, none, paragraph, px, row, spacing, text, width, wrappedRow)
import Element.Font as Font
import Element.Input as Input
import Element.Region as Region
import Format exposing (Format, Stage)
import SizeField
import Target exposing (Rules)
import Ui


{-| One part is `open` to be changed, the others are only summed up.
-}
type alias Model =
    { name : String
    , parts : List Part
    , open : Int
    , arrows : TypedArrowRules
    }


{-| The diameters can be left empty.
-}
type alias TypedArrowRules =
    { minDiameter : String
    , maxDiameter : String
    , shafts : List PartType
    , tips : List PartType
    , fletchings : List PartType
    , sameAllRound : Bool
    }


{-| A stage with its numbers as typed. The distance and size in the
rules are not used.
-}
type alias Part =
    { rules : Rules
    , distance : DistanceField.Model
    , size : String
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
    | ChangedArrowRules TypedArrowRules


blank : Distance.Unit -> Model
blank usualUnit =
    { name = ""
    , parts =
        [ { rules = Target.defaultRules
          , distance = DistanceField.fromDistance usualUnit Nothing
          , size = ""
          , ends = "10"
          , arrows = "3"
          }
        ]
    , open = 0
    , arrows = typeArrowRules ArrowRules.any
    }


fromFormat : Distance.Unit -> Format -> Model
fromFormat usualUnit format =
    { name = format.name
    , parts =
        List.map
            (\stage ->
                { rules = stage.rules
                , distance = DistanceField.fromDistance usualUnit stage.rules.distance
                , size = SizeField.fromSize stage.rules.size
                , ends = String.fromInt stage.ends
                , arrows = String.fromInt stage.arrows
                }
            )
            format.stages
    , open = 0
    , arrows = typeArrowRules format.arrowRules
    }


typeArrowRules : ArrowRules -> TypedArrowRules
typeArrowRules rules =
    let
        typed =
            Maybe.map String.fromFloat >> Maybe.withDefault ""
    in
    { minDiameter = typed rules.minDiameter
    , maxDiameter = typed rules.maxDiameter
    , shafts = rules.shafts
    , tips = rules.tips
    , fletchings = rules.fletchings
    , sameAllRound = rules.sameAllRound
    }


toArrowRules : TypedArrowRules -> Result String ArrowRules
toArrowRules typed =
    let
        limit diameter =
            if String.trim diameter == "" then
                Ok Nothing

            else
                Result.map Just (ArrowType.parseDiameter diameter)

        check least most =
            if Maybe.withDefault False (Maybe.map2 (>) least most) then
                Err "The thinnest arrows cannot be thicker than the thickest."

            else
                Ok (ArrowRules least most typed.shafts typed.tips typed.fletchings typed.sameAllRound)
    in
    Result.map2 check (limit typed.minDiameter) (limit typed.maxDiameter)
        |> Result.andThen identity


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

        ChangedArrowRules arrows ->
            { model | arrows = arrows }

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

        ends =
            List.sum (List.map .ends stages)
    in
    if String.trim model.name == "" then
        Err "Give the round a name to save it."

    else if List.length stages < List.length model.parts then
        Err "Correct the numbers to save it."

    else if ends > Format.maxEnds then
        Err ("A round can have up to " ++ String.fromInt Format.maxEnds ++ " ends. This one has " ++ String.fromInt ends ++ ".")

    else
        toArrowRules model.arrows
            |> Result.mapError (\_ -> "Correct the arrow diameters to save it.")
            |> Result.map (Format (String.trim model.name) stages)


changeFace : Target.Face -> Part -> Part
changeFace face part =
    if part.rules.face == face then
        part

    else
        { part | rules = Target.changeFace face part.rules, size = SizeField.fromSize (Target.usualSize face) }


toStage : Part -> Maybe Stage
toStage part =
    let
        rules =
            part.rules
    in
    Maybe.map4 (\distance size -> Stage { rules | distance = distance, size = size })
        (Result.toMaybe (DistanceField.toDistance part.distance))
        (Result.toMaybe (SizeField.toSize part.size))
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


{-| `partTypes` are the types of a part that can be chosen.
-}
view : (ArrowPart.Part -> List PartType) -> Model -> Element Msg
view partTypes model =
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
               , arrowRulesCard partTypes model.arrows
               , Ui.muted <|
                    case toFormat model of
                        Ok format ->
                            "Maximum score " ++ String.fromInt (Format.maxScore format)

                        Err problem ->
                            problem
               ]
        )


arrowRulesCard : (ArrowPart.Part -> List PartType) -> TypedArrowRules -> Element Msg
arrowRulesCard partTypes typed =
    let
        diameterInput label value change =
            Input.text (width (px 90) :: Ui.decimalInputStyle)
                { onChange = change >> ChangedArrowRules
                , text = value
                , placeholder = Nothing
                , label = Input.labelAbove [ Font.size 14, Font.color Ui.colors.muted ] (text label)
                }

        -- Any number of them can be chosen.
        allowedOption part =
            let
                chosen =
                    ArrowPart.allowed part typed

                change types =
                    ChangedArrowRules (ArrowPart.setAllowed part types typed)
            in
            Ui.option (ArrowPart.partLabel part) (Ui.partChoices (partTypes part) chosen change)
    in
    Ui.card [ spacing 20 ]
        [ column [ width fill, spacing 8 ]
            [ Ui.heading "Allowed arrows"
            , Ui.muted "All arrows are allowed unless you choose something here. You can choose more than one of each."
            ]
        , column [ width fill, spacing 8 ]
            [ el [ Font.semiBold ] (text "Diameter in mm")
            , wrappedRow [ spacing 12 ]
                [ diameterInput "Thinnest" typed.minDiameter (\value -> { typed | minDiameter = value })
                , diameterInput "Thickest" typed.maxDiameter (\value -> { typed | maxDiameter = value })
                ]
            , case toArrowRules typed of
                Err problem ->
                    paragraph [ Font.size 14, Font.color Ui.colors.danger, Region.announce ] [ text problem ]

                Ok _ ->
                    Ui.muted "Leave empty for no limit."
            ]
        , column [ width fill, spacing 20 ] (List.map allowedOption ArrowPart.parts)
        , Ui.muted "You can add more types under Your arrows."
        , Ui.option "Mixing types of arrows in the round"
            [ Ui.choice (not typed.sameAllRound) (ChangedArrowRules { typed | sameAllRound = False }) "Allowed"
            , Ui.choice typed.sameAllRound (ChangedArrowRules { typed | sameAllRound = True }) "Not allowed"
            ]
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
                (\face -> Ui.choice (rules.face == face) (Changed (changeFace face part)) (Target.faceName face))
                Target.faces
            )
        , SizeField.view (\size -> Changed { part | size = size }) "Leave it empty to choose the size when shooting." rules.face part.size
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
