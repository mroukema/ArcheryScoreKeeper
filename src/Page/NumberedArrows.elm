module Page.NumberedArrows exposing (Model, init, view)

{-| To number the arrows of a type, keep notes on each, and compare their
results.
-}

import Arrow.Color as ArrowColor exposing (ArrowColor)
import Arrow.Single as SingleArrow exposing (SingleArrow)
import Arrow.Type as ArrowType
import Arrow.Weight as Weight exposing (Weight)
import Element exposing (Element, alignRight, column, el, fill, minimum, none, padding, paddingXY, paragraph, px, row, shrink, spacing, text, width, wrappedRow)
import Element.Border as Border
import Element.Font as Font
import Element.Input as Input
import Store exposing (CustomArrow, CustomSingle, ShotResult, Store)
import Target exposing (Face)
import Ui
import Units exposing (Units)


{-| `set` is the id of the type of arrows. `count` is how many to add at once,
as typed. Without a `face` the results are for the one shot most.
-}
type alias Model =
    { set : String
    , draft : Maybe Draft
    , count : String
    , face : Maybe Face
    , deleting : Bool
    }


{-| An arrow being added, or changed if it has an id. The weight is as typed.
-}
type alias Draft =
    { id : Maybe String
    , label : String
    , weight : String
    , unit : Weight.Unit
    , notes : String
    , inUse : Bool
    , color : Maybe ArrowColor
    }


init : String -> Model
init set =
    { set = set, draft = Nothing, count = "12", face = Nothing, deleting = False }


toDraft : Units -> Maybe String -> SingleArrow -> Draft
toDraft units id single =
    { id = id
    , label = single.label
    , weight = Maybe.withDefault "" (Maybe.map (.amount >> String.fromFloat) single.weight)
    , unit = Maybe.withDefault (Units.weight units) (Maybe.map .unit single.weight)
    , notes = single.notes
    , inUse = single.inUse
    , color = single.color
    }


{-| The problem is what to tell the user.
-}
fromDraft : List CustomSingle -> Draft -> Result String SingleArrow
fromDraft singles draft =
    let
        label =
            String.trim draft.label

        isTaken =
            List.any (\other -> Just other.id /= draft.id && String.toLower other.single.label == String.toLower label) singles
    in
    case ( SingleArrow.labelProblem label, isTaken ) of
        ( Just problem, _ ) ->
            Err problem

        ( Nothing, True ) ->
            Err "Another arrow of this type already has this number."

        ( Nothing, False ) ->
            Weight.parse Weight.WholeArrow draft.unit draft.weight
                |> Result.map (\weight -> SingleArrow label weight (String.trim draft.notes) draft.inUse draft.color)


type alias Messages msg =
    { changed : Model -> msg
    , addedMany : Int -> msg
    , saved : Maybe String -> SingleArrow -> msg
    , deleted : String -> msg
    }


view : Messages msg -> Store -> CustomArrow -> Model -> List (Element msg)
view messages store { arrow } model =
    let
        singles =
            Store.singlesOf model.set store

        edit draft =
            messages.changed { model | draft = draft, deleting = False }
    in
    [ Ui.muted (ArrowType.describe arrow)
    , Ui.muted "Number your arrows to compare them. When you shoot, every end is assumed to go in order. Tap a score to change which arrow it was."
    , if List.isEmpty singles then
        addManyCard messages model

      else
        Ui.card [ padding 0, spacing 0, Element.clip ]
            (List.map (\item -> singleRow arrow.weight (edit (Just (toDraft store.units (Just item.id) item.single))) item) singles)
    , case model.draft of
        Just draft ->
            form messages arrow.weight singles model draft

        Nothing ->
            if List.isEmpty singles then
                none

            else
                Ui.button (edit (Just (toDraft store.units Nothing (SingleArrow.plain (nextLabel singles))))) "Add an arrow"
    , resultsCard messages store singles model
    ]


nextLabel : List CustomSingle -> String
nextLabel singles =
    List.filterMap (.single >> .label >> String.toInt) singles
        |> List.maximum
        |> Maybe.withDefault 0
        |> (+) 1
        |> String.fromInt


most : Int
most =
    99


addManyCard : Messages msg -> Model -> Element msg
addManyCard messages model =
    Ui.card []
        [ Ui.option "How many arrows do you have?"
            [ Input.text (width (px 80) :: Ui.numberInputStyle)
                { onChange = \count -> messages.changed { model | count = count }
                , text = model.count
                , placeholder = Nothing
                , label = Input.labelHidden "How many arrows do you have?"
                }
            ]
        , case String.toInt (String.trim model.count) of
            Just count ->
                if count >= 1 && count <= most then
                    Ui.primaryButton (messages.addedMany count)
                        (if count == 1 then
                            "Number it 1"

                         else
                            "Number them 1 to " ++ String.fromInt count
                        )

                else
                    Ui.muted ("From 1 to " ++ String.fromInt most)

            Nothing ->
                Ui.muted ("From 1 to " ++ String.fromInt most)
        ]


{-| With how far it is from the weight it is meant to have.
-}
singleRow : Maybe Weight -> msg -> CustomSingle -> Element msg
singleRow target onEdit { single } =
    let
        details =
            List.filter ((/=) "")
                [ if single.inUse then
                    ""

                  else
                    "Not in use"
                , Maybe.withDefault "" (Maybe.map Weight.toString single.weight)
                , Maybe.withDefault "" (Maybe.map2 (\wanted measured -> Weight.compare { target = wanted, measured = measured }) target single.weight)
                ]
    in
    row
        [ width fill
        , paddingXY 12 8
        , spacing 12
        , Border.widthEach { top = 1, bottom = 0, left = 0, right = 0 }
        , Ui.border Ui.Line
        ]
        [ el [ width (shrink |> minimum 36) ] (Ui.arrowNumber [ Font.bold, Font.size 18 ] single)
        , el [ width fill ] (Ui.muted (String.join ", " details))
        , Ui.labelledButton ("Edit arrow " ++ single.label) onEdit "Edit"
        ]


form : Messages msg -> Maybe Weight -> List CustomSingle -> Model -> Draft -> Element msg
form messages target singles model draft =
    let
        change new =
            messages.changed { model | draft = Just new, deleting = False }

        cancel =
            Ui.button (messages.changed { model | draft = Nothing, deleting = False }) "Cancel"
    in
    Ui.card [ spacing 16 ]
        [ Ui.heading <|
            if draft.id == Nothing then
                "Add an arrow"

            else
                "Edit arrow"
        , Input.text (width (px 100) :: Ui.inputStyle)
            { onChange = \label -> change { draft | label = label }
            , text = draft.label
            , placeholder = Nothing
            , label = Input.labelAbove [ Font.semiBold ] (text "Number")
            }
        , Ui.option "Color"
            (Ui.choice (draft.color == Nothing) (change { draft | color = Nothing }) "None"
                :: List.map (\color -> Ui.colorChoice (draft.color == Just color) (change { draft | color = Just color }) color) ArrowColor.all
            )
        , Ui.muted "If you choose one, such as that of the nock, the arrow and its number have this color on the target."
        , Ui.option "Measured weight"
            (Input.text (width (px 100) :: Ui.decimalInputStyle)
                { onChange = \weight -> change { draft | weight = weight }
                , text = draft.weight
                , placeholder = Nothing
                , label = Input.labelHidden "Measured weight"
                }
                :: List.map
                    (\unit -> Ui.choice (draft.unit == unit) (change { draft | unit = unit }) (Weight.unitName unit))
                    Weight.units
            )
        , case target of
            Just weight ->
                Ui.muted ("These arrows are meant to weigh " ++ Weight.toString weight ++ ".")

            Nothing ->
                none
        , Input.multiline (Element.height (shrink |> minimum 110) :: Ui.inputStyle)
            { onChange = \notes -> change { draft | notes = notes }
            , text = draft.notes
            , placeholder = Nothing
            , label = Input.labelAbove [ Font.semiBold ] (text "Notes and history")
            , spellcheck = True
            }
        , Ui.option "In use"
            [ Ui.choice draft.inUse (change { draft | inUse = True }) "Yes"
            , Ui.choice (not draft.inUse) (change { draft | inUse = False }) "No"
            ]
        , if draft.inUse then
            none

          else
            Ui.muted "For a lost or broken arrow. It is skipped when shooting, and keeps its results."
        , case fromDraft singles draft of
            Ok single ->
                Ui.primaryButton (messages.saved draft.id single) "Save arrow"

            Err problem ->
                Ui.muted problem
        , case ( draft.id, model.deleting ) of
            ( Just id, True ) ->
                Ui.card []
                    [ paragraph [] [ text "Delete this arrow with its notes? Rounds keep its number, but its results are no longer compared." ]
                    , row [ spacing 8 ]
                        [ Ui.dangerButton (messages.deleted id) "Delete"
                        , Ui.button (messages.changed { model | deleting = False }) "Cancel"
                        ]
                    ]

            ( Just _, False ) ->
                wrappedRow [ spacing 8 ]
                    [ cancel
                    , Ui.dangerButton (messages.changed { model | deleting = True }) "Delete arrow"
                    ]

            ( Nothing, _ ) ->
                cancel
        ]



-- Results


{-| Only for one target at a time, as scores on different ones do not compare.
-}
resultsCard : Messages msg -> Store -> List CustomSingle -> Model -> Element msg
resultsCard messages store singles model =
    let
        results =
            Store.results (List.map .id singles) store

        faces =
            List.filter (\face -> List.any (\result -> result.face == face) results) Target.faces

        shotsOn face =
            List.length (List.filter (\result -> result.face == face) results)

        shown =
            case List.filter (\face -> Just face == model.face) faces of
                face :: _ ->
                    Just face

                [] ->
                    List.head (List.sortBy (shotsOn >> negate) faces)
    in
    case shown of
        Nothing ->
            none

        Just face ->
            let
                onFace =
                    List.filter (\result -> result.face == face) results

                all =
                    average onFace

                line item =
                    let
                        own =
                            List.filter (\result -> result.id == item.id) onFace
                    in
                    if List.isEmpty own then
                        Nothing

                    else
                        Just (resultRow [] face item.single.label own (signed (average own - all)))
            in
            Ui.card [ padding 0, spacing 0, Element.clip ]
                (column [ width fill, padding 12, spacing 12 ]
                    [ Ui.heading "Results"
                    , if List.length faces > 1 then
                        wrappedRow [ spacing 8 ]
                            (List.map (\other -> Ui.choice (other == face) (messages.changed { model | face = Just other }) (Target.faceName other)) faces)

                      else
                        Ui.muted (Target.faceName face)
                    ]
                    :: columns [ Font.size 13, Ui.font Ui.Muted ] [ "Arrow", "Shots", "X", "Average", "Difference" ]
                    :: List.filterMap line singles
                    ++ [ resultRow [ Font.semiBold ] face "All" onFace "" ]
                )


resultRow : List (Element.Attribute msg) -> Face -> String -> List ShotResult -> String -> Element msg
resultRow attributes face label results difference =
    columns attributes
        [ label
        , String.fromInt (List.length results)
        , if Target.hasX face then
            String.fromInt (List.length (List.filter (\result -> result.score.label == "X") results))

          else
            "–"
        , twoDecimals (average results)
        , difference
        ]


columns : List (Element.Attribute msg) -> List String -> Element msg
columns attributes cells =
    row
        ([ width fill
         , paddingXY 12 10
         , spacing 4
         , Font.variant Font.tabularNumbers
         , Border.widthEach { top = 1, bottom = 0, left = 0, right = 0 }
         , Ui.border Ui.Line
         ]
            ++ attributes
        )
        (List.indexedMap
            (\index cell ->
                el [ width fill ] <|
                    if index == 0 then
                        text cell

                    else
                        el [ alignRight ] (text cell)
            )
            cells
        )


average : List ShotResult -> Float
average results =
    toFloat (List.sum (List.map (.score >> .value) results)) / toFloat (max 1 (List.length results))


signed : Float -> String
signed number =
    let
        hundredths =
            round (number * 100)
    in
    if hundredths > 0 then
        "+" ++ twoDecimals number

    else if hundredths < 0 then
        "−" ++ twoDecimals (abs number)

    else
        "0.00"


twoDecimals : Float -> String
twoDecimals number =
    let
        hundredths =
            round (number * 100)
    in
    String.fromInt (hundredths // 100) ++ "." ++ String.padLeft 2 '0' (String.fromInt (modBy 100 hundredths))
