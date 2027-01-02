module BowsPage exposing (Model, init, view)

{-| To set up bows and the categories they are in.
-}

import ArrowPart exposing (PartType)
import Bow exposing (Bow, Quantity(..), Unit)
import Dict
import Element exposing (Element, alignRight, column, el, fill, minimum, none, padding, paragraph, px, row, shrink, spacing, text, width, wrappedRow)
import Element.Border as Border
import Element.Font as Font
import Element.Input as Input
import Element.Region as Region
import Rounds exposing (CustomBow, Store)
import Ui
import Units


{-| The form for a category is shown first. After that the one for the bow
continues. `deleting` is for the form that is shown.
-}
type alias Model =
    { draft : Maybe Draft
    , category : Maybe CategoryDraft
    , deleting : Bool
    }


{-| A bow being added, or changed if it has an id. The measures are as typed.
-}
type alias Draft =
    { id : Maybe String
    , name : String
    , category : Maybe PartType
    , drawWeight : Typed
    , drawLength : Typed
    , length : Typed
    , notes : String
    }


type alias Typed =
    { amount : String
    , unit : Unit
    }


{-| A category being added, or changed if there is one that it replaces.
-}
type alias CategoryDraft =
    { replaced : Maybe PartType
    , name : String
    , countsAs : List PartType
    }


init : Model
init =
    { draft = Nothing, category = Nothing, deleting = False }


toDraft : Store -> Maybe String -> Bow -> Draft
toDraft store id bow =
    let
        typed usualUnit measure =
            { amount = Maybe.withDefault "" (Maybe.map (.amount >> String.fromFloat) measure)
            , unit = Maybe.withDefault usualUnit (Maybe.map .unit measure)
            }
    in
    { id = id
    , name = bow.name
    , category = bow.category
    , drawWeight = typed (Units.drawWeight store.units) bow.drawWeight
    , drawLength = typed (Units.bowLength store.units) bow.drawLength
    , length = typed (Units.bowLength store.units) bow.length
    , notes = bow.notes
    }


{-| The problem is what to tell the user.
-}
fromDraft : Draft -> Result String Bow
fromDraft draft =
    let
        name =
            String.join " " (String.words draft.name)
    in
    if name == "" then
        Err "Give the bow a name to save it."

    else if String.length name > 20 then
        Err "The name can have up to 20 characters."

    else
        Result.map3 (\weight drawLength length -> Bow name draft.category weight drawLength length (String.trim draft.notes))
            (parse DrawWeight draft.drawWeight)
            (parse DrawLength draft.drawLength)
            (parse Length draft.length)
            |> Result.mapError (\_ -> "Correct the numbers to save it.")


parse : Quantity -> Typed -> Result String (Maybe Bow.Measure)
parse quantity { amount, unit } =
    Bow.parseMeasure quantity unit amount


type alias Messages msg =
    { changed : Model -> msg
    , saved : Maybe String -> Bow -> msg
    , deleted : String -> msg
    , choseDefault : String -> msg
    , savedCategory : Maybe PartType -> PartType -> msg
    , deletedCategory : PartType -> msg
    }


view : Messages msg -> Store -> Model -> List (Element msg)
view messages store model =
    let
        blank =
            Bow "" Nothing Nothing Nothing Nothing ""

        bows =
            Rounds.bowChoices store
    in
    [ Ui.muted "Save your bows to keep track of which one you shoot with. New rounds use the default bow, and you can choose another for each round."
    , if List.isEmpty bows then
        none

      else
        Ui.card [ padding 0, spacing 0, Element.clip ] (List.map (bowRow messages store) bows)
    , case ( model.category, model.draft ) of
        ( Just category, _ ) ->
            categoryForm messages store model category

        ( Nothing, Just draft ) ->
            form messages store model draft

        ( Nothing, Nothing ) ->
            column [ width fill, spacing 24 ]
                [ Ui.primaryButton (messages.changed { init | draft = Just (toDraft store Nothing blank) }) "Add a bow"
                , categoriesCard messages store
                ]
    ]


bowRow : Messages msg -> Store -> CustomBow -> Element msg
bowRow messages store { id, bow } =
    wrappedRow
        [ width fill
        , padding 12
        , spacing 8
        , Border.widthEach { top = 1, bottom = 0, left = 0, right = 0 }
        , Border.color Ui.colors.line
        ]
        [ column [ width (minimum 170 fill), spacing 6 ]
            [ paragraph [ Font.semiBold ] [ text bow.name ]
            , Ui.muted (Bow.describe bow)
            ]
        , row [ alignRight, spacing 8 ]
            [ Ui.labelledButton ("Edit " ++ bow.name) (messages.changed { init | draft = Just (toDraft store (Just id) bow) }) "Edit"
            , if store.defaultBow == Just id then
                el [ padding 12, Font.semiBold ] (text "Default")

              else
                Ui.labelledButton ("Make " ++ bow.name ++ " the default") (messages.choseDefault id) "Make default"
            ]
        ]


form : Messages msg -> Store -> Model -> Draft -> Element msg
form messages store model draft =
    let
        change new =
            messages.changed { model | draft = Just new, deleting = False }

        measure name quantity typed toDraftWith =
            column [ width fill, spacing 8 ]
                [ Ui.option name
                    (Input.text (width (px 100) :: Ui.decimalInputStyle)
                        { onChange = \amount -> change (toDraftWith { typed | amount = amount })
                        , text = typed.amount
                        , placeholder = Nothing
                        , label = Input.labelHidden name
                        }
                        :: List.map
                            (\unit -> Ui.choice (typed.unit == unit) (change (toDraftWith { typed | unit = unit })) (Bow.unitName unit))
                            (Bow.units quantity)
                    )
                , case parse quantity typed of
                    Err problem ->
                        paragraph [ Font.size 14, Font.color Ui.colors.danger, Region.announce ] [ text problem ]

                    Ok _ ->
                        none
                ]
    in
    Ui.card [ spacing 16 ]
        [ Ui.heading <|
            if draft.id == Nothing then
                "Add a bow"

            else
                "Edit bow"
        , Input.text Ui.inputStyle
            { onChange = \name -> change { draft | name = name }
            , text = draft.name
            , placeholder = Nothing
            , label = Input.labelAbove [ Font.semiBold ] (text "Name")
            }

        -- Choosing the same one again clears it.
        , Ui.option "Category"
            (Ui.partChoices (Rounds.bowCategories store)
                (Maybe.withDefault [] (Maybe.map List.singleton draft.category))
                (\chosen -> change { draft | category = List.head (List.reverse chosen) })
                ++ [ Ui.labelledButton "Add a category" (messages.changed { model | category = Just newCategory, deleting = False }) "Other…" ]
            )
        , measure "Draw weight" DrawWeight draft.drawWeight (\typed -> { draft | drawWeight = typed })
        , measure "Draw length" DrawLength draft.drawLength (\typed -> { draft | drawLength = typed })
        , measure "Bow length" Length draft.length (\typed -> { draft | length = typed })
        , Input.multiline (Element.height (shrink |> minimum 110) :: Ui.inputStyle)
            { onChange = \notes -> change { draft | notes = notes }
            , text = draft.notes
            , placeholder = Nothing
            , label = Input.labelAbove [ Font.semiBold ] (text "Notes and history")
            , spellcheck = True
            }
        , Ui.muted "Only the name is required. Some prescribed rounds also ask for the category or draw weight."
        , case fromDraft draft of
            Ok bow ->
                Ui.primaryButton (messages.saved draft.id bow) "Save bow"

            Err problem ->
                Ui.muted problem
        , formButtons messages
            model
            { cancelled = init
            , delete = Maybe.map messages.deleted draft.id
            , question = "Delete this bow with its notes? Rounds you shot with it stay as they are."
            , label = "Delete bow"
            }
        ]


{-| There is nothing to delete if it is new.
-}
formButtons : Messages msg -> Model -> { cancelled : Model, delete : Maybe msg, question : String, label : String } -> Element msg
formButtons messages model { cancelled, delete, question, label } =
    let
        cancel =
            Ui.button (messages.changed cancelled) "Cancel"
    in
    case ( delete, model.deleting ) of
        ( Just msg, True ) ->
            Ui.card []
                [ paragraph [] [ text question ]
                , row [ spacing 8 ]
                    [ Ui.dangerButton msg "Delete"
                    , Ui.button (messages.changed { model | deleting = False }) "Cancel"
                    ]
                ]

        ( Just _, False ) ->
            wrappedRow [ spacing 8 ]
                [ cancel
                , Ui.dangerButton (messages.changed { model | deleting = True }) label
                ]

        ( Nothing, _ ) ->
            cancel



-- Categories


newCategory : CategoryDraft
newCategory =
    { replaced = Nothing, name = "", countsAs = [] }


categoriesCard : Messages msg -> Store -> Element msg
categoriesCard messages store =
    let
        known =
            Rounds.bowCategories store

        categoryRow { category } =
            let
                countsAs =
                    List.map (\id -> PartType id (ArrowPart.nameOfId known id) []) category.countsAs
            in
            row
                [ width fill
                , padding 12
                , spacing 8
                , Border.widthEach { top = 1, bottom = 0, left = 0, right = 0 }
                , Border.color Ui.colors.line
                ]
                [ column [ width fill, spacing 6 ]
                    [ paragraph [ Font.semiBold ] [ text category.name ]
                    , Ui.muted <|
                        if List.isEmpty countsAs then
                            "Matches only its own name"

                        else
                            "Also counts as " ++ String.toLower (String.join ", " (List.map .name countsAs))
                    ]
                , Ui.labelledButton ("Edit " ++ category.name)
                    (messages.changed { init | category = Just { replaced = Just category, name = category.name, countsAs = countsAs } })
                    "Edit"
                ]
    in
    Ui.card [ padding 0, spacing 0, Element.clip ]
        (column [ width fill, padding 12, spacing 12 ]
            [ Ui.heading "Your own categories"
            , Ui.muted "Categories of bows that are not in the app's list."
            , Ui.button (messages.changed { init | category = Just newCategory }) "Add a category"
            ]
            :: List.map categoryRow (Dict.values store.categories)
        )


categoryForm : Messages msg -> Store -> Model -> CategoryDraft -> Element msg
categoryForm messages store model draft =
    let
        change new =
            messages.changed { model | category = Just new, deleting = False }

        others =
            List.filter (\category -> Maybe.map .id draft.replaced /= Just category.id) (Rounds.bowCategories store)

        name =
            String.join " " (String.words draft.name)
    in
    Ui.card [ spacing 16 ]
        [ Ui.heading <|
            if draft.replaced == Nothing then
                "Add a category"

            else
                "Edit category"
        , Input.text Ui.inputStyle
            { onChange = \typed -> change { draft | name = typed }
            , text = draft.name
            , placeholder = Nothing
            , label = Input.labelAbove [ Font.semiBold ] (text "Name")
            }
        , Ui.option "Also counts as"
            (Ui.partChoices others draft.countsAs (\countsAs -> change { draft | countsAs = countsAs }))
        , Ui.muted <|
            if List.isEmpty draft.countsAs then
                "Only rounds that ask for this name, or allow any bow, will accept it."

            else
                "Rounds that allow " ++ String.toLower (String.join " or " (List.map .name draft.countsAs)) ++ " will accept it too."
        , if name == "" then
            Ui.muted "Give the category a name to save it."

          else if String.length name > 20 then
            Ui.muted "The name can have up to 20 characters."

          else if List.any (\other -> ArrowPart.normalize other.name == ArrowPart.normalize name) others then
            Ui.muted "There already is a category with this name."

          else
            Ui.primaryButton (messages.savedCategory draft.replaced (ArrowPart.custom name (List.map .id draft.countsAs))) "Save category"
        , formButtons messages
            model
            { cancelled = { model | category = Nothing, deleting = False }
            , delete = Maybe.map messages.deletedCategory draft.replaced
            , question = "Delete this category? Bows and rounds that use it keep it."
            , label = "Delete category"
            }
        ]
