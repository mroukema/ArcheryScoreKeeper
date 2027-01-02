module Page.Arrows exposing (view)

{-| To set up arrows and the types of their parts.
-}

import Arrow.Length as ArrowLength
import Arrow.Part as ArrowPart exposing (Part, PartType)
import Arrow.Type as ArrowType exposing (ArrowType)
import Arrow.Weight as Weight
import Dict
import Element exposing (Element, alignRight, column, el, fill, link, none, padding, paddingXY, paragraph, px, row, spacing, text, width, wrappedRow)
import Element.Border as Border
import Element.Font as Font
import Element.Input as Input
import Element.Region as Region
import Model exposing (ArrowDraft, ArrowForms, Model, Msg(..), PartDraft, Question(..))
import Page.Layout as Layout
import Route
import Store exposing (Store)
import Ui
import Units exposing (Units)
import Words


{-| To set up arrows and choose the default.
-}
view : Model -> ArrowForms -> Element Msg
view model forms =
    let
        custom =
            Dict.values model.store.arrows
                |> List.sortBy (.arrow >> .name >> String.toLower)

        arrowRow id arrow =
            wrappedRow
                [ width fill
                , padding 12
                , spacing 8
                , Border.widthEach { top = 1, bottom = 0, left = 0, right = 0 }
                , Ui.border Ui.Line
                ]
                [ column [ width (Element.minimum 170 fill), spacing 6 ]
                    [ paragraph [ Font.semiBold ] [ text arrow.name ]
                    , Ui.muted (ArrowType.describe arrow)
                    , case id of
                        Just set ->
                            link [ paddingXY 0 8, Font.size 14, Ui.font Ui.Accent, Region.description ("Numbers of " ++ arrow.name) ]
                                { url = Route.numberedUrl set
                                , label =
                                    text <|
                                        case List.length (Store.singlesOf set model.store) of
                                            0 ->
                                                "Number these arrows"

                                            count ->
                                                Words.plural count "numbered arrow"
                                }

                        Nothing ->
                            none
                    ]
                , row [ alignRight, spacing 8 ]
                    [ if id == Nothing then
                        none

                      else
                        Ui.labelledButton ("Edit " ++ arrow.name)
                            (EditedArrow (Just (toDraft model.store.units id (Just arrow))))
                            "Edit"
                    , if model.store.defaultArrow == id then
                        el [ padding 12, Font.semiBold ] (text "Default")

                      else
                        Ui.labelledButton ("Make " ++ arrow.name ++ " the default") (ChoseDefaultArrow id) "Make default"
                    ]
                ]
    in
    Layout.narrowPage
        [ Layout.backLink Route.homeUrl "Home"
        , Layout.title "Your arrows"
        , Layout.saveWarning model
        , Ui.muted "The diameter decides whether an arrow touches a line. New rounds use the default arrows, and you can choose others for each round."
        , Ui.card [ padding 0, spacing 0, Element.clip ]
            (List.map (\{ id, arrow } -> arrowRow (Just id) arrow) custom
                ++ [ arrowRow Nothing ArrowType.standard ]
            )
        , case ( forms.part, forms.arrow ) of
            ( Just part, _ ) ->
                partForm model part

            ( Nothing, Just arrow ) ->
                arrowForm model arrow

            ( Nothing, Nothing ) ->
                column [ width fill, spacing 24 ] [ Ui.primaryButton (EditedArrow (Just (toDraft model.store.units Nothing Nothing))) "Add arrows", partsCard model.store ]
        ]


toDraft : Units -> Maybe String -> Maybe ArrowType -> ArrowDraft
toDraft units id maybeArrow =
    let
        arrow =
            Maybe.withDefault ArrowType.standard maybeArrow

        typed =
            Maybe.map (.amount >> String.fromFloat) >> Maybe.withDefault ""

        unitOr default =
            Maybe.map .unit >> Maybe.withDefault default
    in
    { id = id
    , name = Maybe.withDefault "" (Maybe.map .name maybeArrow)
    , diameter = Maybe.withDefault "" (Maybe.map (.diameter >> String.fromFloat) maybeArrow)
    , length = typed arrow.length
    , lengthUnit = unitOr (Units.length units) arrow.length
    , spine = arrow.spine
    , weight = typed arrow.weight
    , weightUnit = unitOr (Units.weight units) arrow.weight
    , tipWeight = typed arrow.tipWeight
    , tipWeightUnit = unitOr (Units.weight units) arrow.tipWeight
    , shaft = arrow.shaft
    , tip = arrow.tip
    , fletching = arrow.fletching
    }


arrowForm : Model -> ArrowDraft -> Element Msg
arrowForm model draft =
    let
        -- Choosing the same one again clears it.
        partOption part =
            let
                used =
                    ArrowPart.get part draft

                change types =
                    EditedArrow (Just (ArrowPart.set part (List.head (List.reverse types)) draft))
            in
            Ui.option (ArrowPart.partLabel part)
                (Ui.partChoices (Store.partTypes model.store part) (Maybe.withDefault [] (Maybe.map List.singleton used)) change
                    ++ [ Ui.labelledButton ("Add a type of " ++ ArrowPart.partId part) (EditedPart (Just (newPart part))) "Other…" ]
                )

        measure name typed change unitChoices =
            Ui.option name
                (Input.text (width (px 100) :: Ui.decimalInputStyle)
                    { onChange = \new -> EditedArrow (Just (change new))
                    , text = typed
                    , placeholder = Nothing
                    , label = Input.labelHidden name
                    }
                    :: unitChoices
                )

        weightUnits used change =
            List.map (\unit -> Ui.choice (used == unit) (EditedArrow (Just (change unit))) (Weight.unitName unit)) Weight.units
    in
    Ui.card [ spacing 16 ]
        [ Ui.heading <|
            if draft.id == Nothing then
                "Add arrows"

            else
                "Edit arrows"
        , Input.text Ui.inputStyle
            { onChange = \name -> EditedArrow (Just { draft | name = name })
            , text = draft.name
            , placeholder = Nothing
            , label = Input.labelAbove [ Font.semiBold ] (text "Name")
            }
        , Input.text (width (px 100) :: Ui.decimalInputStyle)
            { onChange = \diameter -> EditedArrow (Just { draft | diameter = diameter })
            , text = draft.diameter
            , placeholder = Nothing
            , label = Input.labelAbove [ Font.semiBold ] (text "Diameter in mm")
            }
        , measure "Length" draft.length (\new -> { draft | length = new }) <|
            List.map
                (\unit -> Ui.choice (draft.lengthUnit == unit) (EditedArrow (Just { draft | lengthUnit = unit })) (ArrowLength.unitName unit))
                ArrowLength.units
        , column [ width fill, spacing 8 ]
            [ Input.text (width (px 150) :: Ui.inputStyle)
                { onChange = \new -> EditedArrow (Just { draft | spine = new })
                , text = draft.spine
                , placeholder = Nothing
                , label = Input.labelAbove [ Font.semiBold ] (text "Spine")
                }
            , Ui.muted "Such as 500, or 45-50 lb for wood."
            ]
        , column [ width fill, spacing 16 ]
            [ measure "Total weight" draft.weight (\new -> { draft | weight = new }) <|
                weightUnits draft.weightUnit (\unit -> { draft | weightUnit = unit })
            , measure "Tip weight" draft.tipWeight (\new -> { draft | tipWeight = new }) <|
                weightUnits draft.tipWeightUnit (\unit -> { draft | tipWeightUnit = unit })
            , Ui.muted "The weights these arrows are meant to have. If you number them, you can record what each one really weighs."
            ]
        , column [ width fill, spacing 16 ] (List.map partOption ArrowPart.parts)
        , Ui.muted "Only the name and diameter are required. Some prescribed rounds also ask for the shaft, tip or fletching."
        , case ArrowType.fromTyped draft of
            Ok arrow ->
                Ui.primaryButton (SavedArrow arrow) "Save arrows"

            Err problem ->
                Ui.muted problem
        , case ( draft.id, model.confirming ) of
            ( Just id, Just DeleteArrow ) ->
                Layout.questionCard
                    ("Delete these arrows? Rounds you shot with them stay as they are."
                        ++ (if List.isEmpty (Store.singlesOf id model.store) then
                                ""

                            else
                                " Their numbers and notes are deleted too."
                           )
                    )
                    (DeletedArrow id)
                    "Delete"

            ( Just _, _ ) ->
                wrappedRow [ spacing 8 ]
                    [ Ui.button (EditedArrow Nothing) "Cancel"
                    , Ui.dangerButton (Asked DeleteArrow) "Delete arrows"
                    ]

            ( Nothing, _ ) ->
                Ui.button (EditedArrow Nothing) "Cancel"
        ]


newPart : Part -> PartDraft
newPart part =
    { part = part, replaced = Nothing, name = "", countsAs = [] }


{-| The types of shafts, tips and fletchings that the user added.
-}
partsCard : Store -> Element Msg
partsCard store =
    let
        partRow { part, partType } =
            let
                known =
                    Store.partTypes store part

                names =
                    List.map (ArrowPart.nameOfId known) partType.countsAs
            in
            row
                [ width fill
                , padding 12
                , spacing 8
                , Border.widthEach { top = 1, bottom = 0, left = 0, right = 0 }
                , Ui.border Ui.Line
                ]
                [ column [ width fill, spacing 6 ]
                    [ paragraph [ Font.semiBold ] [ text partType.name ]
                    , Ui.muted <|
                        ArrowPart.partLabel part
                            ++ (if List.isEmpty names then
                                    ", matches only its own name"

                                else
                                    ", also counts as " ++ String.toLower (String.join ", " names)
                               )
                    ]
                , Ui.labelledButton ("Edit " ++ partType.name)
                    (EditedPart
                        (Just
                            { part = part
                            , replaced = Just partType
                            , name = partType.name
                            , countsAs = List.map (\id -> PartType id (ArrowPart.nameOfId known id) []) partType.countsAs
                            }
                        )
                    )
                    "Edit"
                ]
    in
    Ui.card [ padding 0, spacing 0, Element.clip ]
        (column [ width fill, padding 12, spacing 12 ]
            [ Ui.heading "Your own types"
            , Ui.muted "Shafts, tips and fletchings that are not in the app's lists."
            , Ui.button (EditedPart (Just (newPart ArrowPart.Shaft))) "Add a type"
            ]
            :: List.map partRow (Dict.values store.parts)
        )


partForm : Model -> PartDraft -> Element Msg
partForm model draft =
    let
        known =
            Store.partTypes model.store draft.part

        isReplaced partType =
            Maybe.map .id draft.replaced == Just partType.id

        others =
            List.filter (not << isReplaced) known

        name =
            String.join " " (String.words draft.name)
    in
    Ui.card [ spacing 16 ]
        [ Ui.heading <|
            if draft.replaced == Nothing then
                "Add a type"

            else
                "Edit " ++ ArrowPart.partId draft.part ++ " type"
        , if draft.replaced == Nothing then
            Ui.option "Part"
                (List.map
                    (\part -> Ui.choice (draft.part == part) (EditedPart (Just { draft | part = part, countsAs = [] })) (ArrowPart.partLabel part))
                    ArrowPart.parts
                )

          else
            none
        , Input.text Ui.inputStyle
            { onChange = \typed -> EditedPart (Just { draft | name = typed })
            , text = draft.name
            , placeholder = Nothing
            , label = Input.labelAbove [ Font.semiBold ] (text "Name")
            }
        , Ui.option "Also counts as"
            (Ui.partChoices others draft.countsAs (\countsAs -> EditedPart (Just { draft | countsAs = countsAs })))
        , Ui.muted <|
            if List.isEmpty draft.countsAs then
                "Only rounds that ask for this name, or allow anything, will accept it."

            else
                "Rounds that allow " ++ String.toLower (String.join " or " (List.map .name draft.countsAs)) ++ " will accept it too."
        , if name == "" then
            Ui.muted "Give the type a name to save it."

          else if String.length name > 20 then
            Ui.muted "The name can have up to 20 characters."

          else if List.any (\other -> ArrowPart.normalize other.name == ArrowPart.normalize name) others then
            Ui.muted "There already is a type with this name."

          else
            Ui.primaryButton (SavedPart (ArrowPart.custom name (List.map .id draft.countsAs))) "Save type"
        , case ( draft.replaced, model.confirming ) of
            ( Just partType, Just DeletePart ) ->
                Layout.questionCard "Delete this type? Arrows and rounds that use it keep it." (DeletedPart draft.part partType) "Delete"

            ( Just _, _ ) ->
                wrappedRow [ spacing 8 ]
                    [ Ui.button (EditedPart Nothing) "Cancel"
                    , Ui.dangerButton (Asked DeletePart) "Delete type"
                    ]

            ( Nothing, _ ) ->
                Ui.button (EditedPart Nothing) "Cancel"
        ]
