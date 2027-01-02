module BowsPage exposing (Model, init, view)

{-| To set up bows, their accessories and the categories and types of those.
-}

import Accessory exposing (Accessory)
import ArrowPart exposing (PartType)
import Bow exposing (Bow, Quantity(..), Unit)
import Dict
import Element exposing (Element, alignRight, column, el, fill, minimum, none, padding, paragraph, px, row, shrink, spacing, text, width, wrappedRow)
import Element.Border as Border
import Element.Font as Font
import Element.Input as Input
import Element.Region as Region
import Rounds exposing (CustomBow, Store, TypeOf(..))
import Ui
import Units


{-| The form for a type is shown first, then that for an accessory, then that for a
preset of the bow, and then the one for the bow. Each continues after the one before it. `deleting` is for the form
that is shown.
-}
type alias Model =
    { draft : Maybe Draft
    , typeDraft : Maybe TypeDraft
    , accessory : Maybe AccessoryDraft
    , preset : Maybe PresetDraft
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
    , braceHeight : Typed
    , notes : String
    , accessories : List String
    , presets : List Bow.Preset
    }


type alias Typed =
    { amount : String
    , unit : Unit
    }


{-| An accessory being added, or changed if it has an id.
-}
type alias AccessoryDraft =
    { id : Maybe String
    , accessory : Accessory
    }


{-| A preset being added, or changed if there is the name of one that it replaces. It
is stored with the bow.
-}
type alias PresetDraft =
    { replaced : Maybe String
    , name : String
    , accessories : List String
    }


{-| A category of bows or type of accessory being added, or changed if there is one
that it replaces.
-}
type alias TypeDraft =
    { what : TypeOf
    , replaced : Maybe PartType
    , name : String
    , countsAs : List PartType
    }


init : Model
init =
    { draft = Nothing, typeDraft = Nothing, accessory = Nothing, preset = Nothing, deleting = False }


toDraft : Store -> Maybe String -> Bow -> Draft
toDraft store id bow =
    let
        typed usualUnit measure =
            { amount = Maybe.withDefault "" (Maybe.map (.amount >> String.fromFloat) measure)
            , unit = Maybe.withDefault usualUnit (Maybe.map .unit measure)
            }

        -- Without deleted ones.
        known =
            List.filter (\attached -> Dict.member attached store.accessories)
    in
    { id = id
    , name = bow.name
    , category = bow.category
    , drawWeight = typed (Units.drawWeight store.units) bow.drawWeight
    , drawLength = typed (Units.bowLength store.units) bow.drawLength
    , length = typed (Units.bowLength store.units) bow.length
    , braceHeight = typed (Units.bowLength store.units) bow.braceHeight
    , notes = bow.notes
    , accessories = known bow.accessories
    , presets = List.map (\preset -> { preset | accessories = known preset.accessories }) bow.presets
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
        Result.map4 (\weight drawLength length braceHeight -> Bow name draft.category weight drawLength length braceHeight (String.trim draft.notes) draft.accessories draft.presets)
            (parse DrawWeight draft.drawWeight)
            (parse DrawLength draft.drawLength)
            (parse Length draft.length)
            (parse BraceHeight draft.braceHeight)
            |> Result.mapError (\_ -> "Correct the numbers to save it.")


parse : Quantity -> Typed -> Result String (Maybe Bow.Measure)
parse quantity { amount, unit } =
    Bow.parseMeasure quantity unit amount


type alias Messages msg =
    { changed : Model -> msg
    , saved : Maybe String -> Bow -> msg
    , deleted : String -> msg
    , choseDefault : String -> msg
    , chosePreset : Bow.Shot -> msg
    , savedType : TypeOf -> Maybe PartType -> PartType -> msg
    , deletedType : TypeOf -> PartType -> msg
    , savedAccessory : Maybe String -> Accessory -> msg
    , deletedAccessory : String -> msg
    }


view : Messages msg -> Store -> Model -> List (Element msg)
view messages store model =
    let
        blank =
            Bow "" Nothing Nothing Nothing Nothing Nothing "" [] []

        bows =
            Rounds.bowChoices store
    in
    [ Ui.muted "Save your bows to keep track of which one you shoot with. New rounds use the default bow, and you can choose another for each round."
    , if List.isEmpty bows then
        none

      else
        Ui.card [ padding 0, spacing 0, Element.clip ] (List.map (bowRow messages store (model.draft == Nothing)) bows)
    , case ( model.typeDraft, model.accessory, model.draft ) of
        ( Just typeDraft, _, _ ) ->
            typeForm messages store model typeDraft

        ( Nothing, Just accessory, _ ) ->
            accessoryForm messages store model accessory

        ( Nothing, Nothing, Just draft ) ->
            case model.preset of
                Just preset ->
                    presetForm messages store model draft preset

                Nothing ->
                    form messages store model draft

        ( Nothing, Nothing, Nothing ) ->
            column [ width fill, spacing 24 ]
                [ Ui.primaryButton (messages.changed { init | draft = Just (toDraft store Nothing blank) }) "Add a bow"
                , accessoriesCard messages store
                , typesCard messages store
                ]
    ]


{-| While a bow is being edited, its accessories are chosen in the form.
-}
bowRow : Messages msg -> Store -> Bool -> CustomBow -> Element msg
bowRow messages store canSwap { id, bow } =
    let
        shot =
            Rounds.bowFor store (Just id)

        presets =
            if canSwap then
                Maybe.withDefault [] (Maybe.map (Rounds.presetsFor store) shot)

            else
                []
    in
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
            , case Maybe.withDefault [] (Maybe.map .accessories shot) of
                [] ->
                    none

                attached ->
                    Ui.muted ("With " ++ String.join ", " (List.map .name attached))
            ]
        , row [ alignRight, spacing 8 ]
            [ Ui.labelledButton ("Edit " ++ bow.name) (messages.changed { init | draft = Just (toDraft store (Just id) bow) }) "Edit"
            , if store.defaultBow == Just id then
                el [ padding 12, Font.semiBold ] (text "Default")

              else
                Ui.labelledButton ("Make " ++ bow.name ++ " the default") (messages.choseDefault id) "Make default"
            ]
        , if List.isEmpty presets then
            none

          else
            wrappedRow [ width fill, spacing 8 ]
                (List.map (\preset -> Ui.choice preset.isOn (messages.chosePreset preset.bow) preset.name) presets)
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
            (Ui.partChoices (Rounds.typesOf BowCategory store)
                (Maybe.withDefault [] (Maybe.map List.singleton draft.category))
                (\chosen -> change { draft | category = List.head (List.reverse chosen) })
                ++ [ Ui.labelledButton "Add a category" (messages.changed { model | typeDraft = Just (newType BowCategory), deleting = False }) "Other…" ]
            )
        , measure "Draw weight" DrawWeight draft.drawWeight (\typed -> { draft | drawWeight = typed })
        , measure "Draw length" DrawLength draft.drawLength (\typed -> { draft | drawLength = typed })
        , measure "Bow length" Length draft.length (\typed -> { draft | length = typed })
        , measure "Brace height" BraceHeight draft.braceHeight (\typed -> { draft | braceHeight = typed })
        , accessoryOption messages store model draft.accessories (\accessories -> change { draft | accessories = accessories })
        , if Dict.isEmpty store.accessories then
            none

          else
            presetOption messages model draft
        , notesInput draft.notes (\notes -> change { draft | notes = notes })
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


{-| What is attached, or is in a preset.
-}
accessoryOption : Messages msg -> Store -> Model -> List String -> (List String -> msg) -> Element msg
accessoryOption messages store model chosen toMsg =
    let
        toggle id =
            if List.member id chosen then
                List.filter ((/=) id) chosen

            else
                chosen ++ [ id ]
    in
    Ui.option "Accessories"
        (List.map
            (\{ id, accessory } -> Ui.choice (List.member id chosen) (toMsg (toggle id)) accessory.name)
            (Rounds.accessoryChoices store)
            ++ [ Ui.labelledButton "Add an accessory" (messages.changed { model | accessory = Just newAccessory, deleting = False }) "Add…" ]
        )



-- Presets


isSame : List String -> List String -> Bool
isSame accessories others =
    List.sort accessories == List.sort others


{-| The chosen one can be changed.
-}
presetOption : Messages msg -> Model -> Draft -> Element msg
presetOption messages model draft =
    let
        edit preset =
            messages.changed { model | preset = Just preset, deleting = False }

        isChosen preset =
            isSame preset.accessories draft.accessories
    in
    column [ width fill, spacing 8 ]
        [ Ui.option "Presets"
            (List.map
                (\preset -> Ui.choice (isChosen preset) (messages.changed { model | draft = Just { draft | accessories = preset.accessories }, deleting = False }) preset.name)
                draft.presets
                ++ [ Ui.labelledButton "Add a preset" (edit { replaced = Nothing, name = "", accessories = draft.accessories }) "Add…" ]
            )
        , if List.isEmpty draft.presets then
            Ui.muted "If you shoot this bow in different ways, save the accessories for each to swap between them quickly."

          else
            wrappedRow [ spacing 8 ]
                (List.filter isChosen draft.presets
                    |> List.map (\{ name, accessories } -> Ui.labelledButton ("Edit preset " ++ name) (edit { replaced = Just name, name = name, accessories = accessories }) "Edit preset")
                )
        ]


presetForm : Messages msg -> Store -> Model -> Draft -> PresetDraft -> Element msg
presetForm messages store model draft preset =
    let
        change new =
            messages.changed { model | preset = Just new, deleting = False }

        others =
            List.filter (\other -> Just other.name /= preset.replaced) draft.presets

        name =
            String.join " " (String.words preset.name)

        done new =
            { model | draft = Just new, preset = Nothing, deleting = False }

        saved =
            Bow.Preset name preset.accessories

        presets =
            if preset.replaced == Nothing then
                draft.presets ++ [ saved ]

            else
                List.map
                    (\other ->
                        if Just other.name == preset.replaced then
                            saved

                        else
                            other
                    )
                    draft.presets
    in
    Ui.card [ spacing 16 ]
        [ Ui.heading <|
            if preset.replaced == Nothing then
                "Add a preset"

            else
                "Edit preset"
        , Input.text Ui.inputStyle
            { onChange = \typed -> change { preset | name = typed }
            , text = preset.name
            , placeholder = Nothing
            , label = Input.labelAbove [ Font.semiBold ] (text "Name")
            }
        , accessoryOption messages store model preset.accessories (\accessories -> change { preset | accessories = accessories })
        , Ui.muted "A preset can also have no accessories, for the bare bow."
        , if name == "" then
            Ui.muted "Give the preset a name to save it."

          else if String.length name > 20 then
            Ui.muted "The name can have up to 20 characters."

          else if List.any (\other -> ArrowPart.normalize other.name == ArrowPart.normalize name) others then
            Ui.muted "This bow already has a preset with this name."

          else
            case List.filter (.accessories >> isSame preset.accessories) others of
                same :: _ ->
                    Ui.muted ("The preset " ++ same.name ++ " has the same accessories.")

                [] ->
                    Ui.primaryButton (messages.changed (done { draft | presets = presets, accessories = preset.accessories })) "Save preset"
        , formButtons messages
            model
            { cancelled = { model | preset = Nothing, deleting = False }
            , delete = Maybe.map (\_ -> messages.changed (done { draft | presets = others })) preset.replaced
            , question = "Delete this preset? The accessories themselves are kept."
            , label = "Delete preset"
            }
        ]



-- Accessories


newAccessory : AccessoryDraft
newAccessory =
    { id = Nothing, accessory = Accessory "" Nothing "" }


accessoriesCard : Messages msg -> Store -> Element msg
accessoriesCard messages store =
    let
        accessoryRow { id, accessory } =
            let
                bows =
                    Rounds.bowChoices store
                        |> List.filter (\{ bow } -> List.member id bow.accessories)
                        |> List.map (.bow >> .name)

                details =
                    List.filterMap identity
                        [ Maybe.map .name accessory.kind
                        , if List.isEmpty bows then
                            Nothing

                          else
                            Just ("on " ++ String.join ", " bows)
                        ]
            in
            row
                [ width fill
                , padding 12
                , spacing 8
                , Border.widthEach { top = 1, bottom = 0, left = 0, right = 0 }
                , Border.color Ui.colors.line
                ]
                [ column [ width fill, spacing 6 ]
                    [ paragraph [ Font.semiBold ] [ text accessory.name ]
                    , if List.isEmpty details then
                        none

                      else
                        Ui.muted (String.join ", " details)
                    ]
                , Ui.labelledButton ("Edit " ++ accessory.name)
                    (messages.changed { init | accessory = Just { id = Just id, accessory = accessory } })
                    "Edit"
                ]
    in
    Ui.card [ padding 0, spacing 0, Element.clip ]
        (column [ width fill, padding 12, spacing 12 ]
            [ Ui.heading "Your accessories"
            , Ui.muted "Sights, stabilizers and anything else you attach to your bows. Attach them by editing a bow."
            , Ui.button (messages.changed { init | accessory = Just newAccessory }) "Add an accessory"
            ]
            :: List.map accessoryRow (Rounds.accessoryChoices store)
        )


accessoryForm : Messages msg -> Store -> Model -> AccessoryDraft -> Element msg
accessoryForm messages store model { id, accessory } =
    let
        change new =
            messages.changed { model | accessory = Just { id = id, accessory = new }, deleting = False }

        name =
            String.join " " (String.words accessory.name)
    in
    Ui.card [ spacing 16 ]
        [ Ui.heading <|
            if id == Nothing then
                "Add an accessory"

            else
                "Edit accessory"
        , Input.text Ui.inputStyle
            { onChange = \typed -> change { accessory | name = typed }
            , text = accessory.name
            , placeholder = Nothing
            , label = Input.labelAbove [ Font.semiBold ] (text "Name")
            }

        -- Choosing the same one again clears it.
        , Ui.option "Type"
            (Ui.partChoices (Rounds.typesOf AccessoryType store)
                (Maybe.withDefault [] (Maybe.map List.singleton accessory.kind))
                (\chosen -> change { accessory | kind = List.head (List.reverse chosen) })
                ++ [ Ui.labelledButton "Add a type" (messages.changed { model | typeDraft = Just (newType AccessoryType), deleting = False }) "Other…" ]
            )
        , notesInput accessory.notes (\notes -> change { accessory | notes = notes })
        , Ui.muted "Only the name is required. Some prescribed rounds also ask for the type."
        , if name == "" then
            Ui.muted "Give the accessory a name to save it."

          else if String.length name > 30 then
            Ui.muted "The name can have up to 30 characters."

          else
            Ui.primaryButton (messages.savedAccessory id { accessory | name = name, notes = String.trim accessory.notes }) "Save accessory"
        , formButtons messages
            model
            { cancelled = { model | accessory = Nothing, deleting = False }
            , delete = Maybe.map messages.deletedAccessory id
            , question = "Delete this accessory with its notes? It is taken off your bows. Rounds you shot with it stay as they are."
            , label = "Delete accessory"
            }
        ]


notesInput : String -> (String -> msg) -> Element msg
notesInput notes toMsg =
    Input.multiline (Element.height (shrink |> minimum 110) :: Ui.inputStyle)
        { onChange = toMsg
        , text = notes
        , placeholder = Nothing
        , label = Input.labelAbove [ Font.semiBold ] (text "Notes and history")
        , spellcheck = True
        }



-- Categories and types


newType : TypeOf -> TypeDraft
newType what =
    { what = what, replaced = Nothing, name = "", countsAs = [] }


typesCard : Messages msg -> Store -> Element msg
typesCard messages store =
    let
        typeRow what partType =
            let
                countsAs =
                    List.map (\id -> PartType id (ArrowPart.nameOfId (Rounds.typesOf what store) id) []) partType.countsAs

                label =
                    case what of
                        BowCategory ->
                            "Bow category"

                        AccessoryType ->
                            "Accessory"
            in
            row
                [ width fill
                , padding 12
                , spacing 8
                , Border.widthEach { top = 1, bottom = 0, left = 0, right = 0 }
                , Border.color Ui.colors.line
                ]
                [ column [ width fill, spacing 6 ]
                    [ paragraph [ Font.semiBold ] [ text partType.name ]
                    , Ui.muted <|
                        if List.isEmpty countsAs then
                            label ++ ", matches only its own name"

                        else
                            label ++ ", also counts as " ++ String.toLower (String.join ", " (List.map .name countsAs))
                    ]
                , Ui.labelledButton ("Edit " ++ partType.name)
                    (messages.changed { init | typeDraft = Just { what = what, replaced = Just partType, name = partType.name, countsAs = countsAs } })
                    "Edit"
                ]

        rows what =
            Dict.values >> List.map (.partType >> typeRow what)
    in
    Ui.card [ padding 0, spacing 0, Element.clip ]
        (column [ width fill, padding 12, spacing 12 ]
            [ Ui.heading "Your own types"
            , Ui.muted "Categories of bows and types of accessories that are not in the app's lists."
            , wrappedRow [ spacing 8 ]
                [ Ui.button (messages.changed { init | typeDraft = Just (newType BowCategory) }) "Add a category"
                , Ui.button (messages.changed { init | typeDraft = Just (newType AccessoryType) }) "Add an accessory type"
                ]
            ]
            :: rows BowCategory store.categories
            ++ rows AccessoryType store.accessoryTypes
        )


typeForm : Messages msg -> Store -> Model -> TypeDraft -> Element msg
typeForm messages store model draft =
    let
        change new =
            messages.changed { model | typeDraft = Just new, deleting = False }

        others =
            List.filter (\partType -> Maybe.map .id draft.replaced /= Just partType.id) (Rounds.typesOf draft.what store)

        name =
            String.join " " (String.words draft.name)

        countsAs =
            String.toLower (String.join " or " (List.map .name draft.countsAs))

        -- Rounds name the categories they allow, but the accessories they do not.
        words =
            case draft.what of
                BowCategory ->
                    { add = "Add a category"
                    , noun = "category"
                    , effect =
                        if List.isEmpty draft.countsAs then
                            "Only rounds that ask for this name, or allow any bow, will accept it."

                        else
                            "Rounds that allow " ++ countsAs ++ " will accept it too."
                    , deleting = "Delete this category? Bows and rounds that use it keep it."
                    }

                AccessoryType ->
                    { add = "Add an accessory type"
                    , noun = "type"
                    , effect =
                        if List.isEmpty draft.countsAs then
                            "Only rounds that rule out this name will refuse it."

                        else
                            "Rounds that do not allow " ++ countsAs ++ " will refuse it too."
                    , deleting = "Delete this type? Accessories and rounds that use it keep it."
                    }
    in
    Ui.card [ spacing 16 ]
        [ Ui.heading <|
            if draft.replaced == Nothing then
                words.add

            else
                "Edit " ++ words.noun
        , Input.text Ui.inputStyle
            { onChange = \typed -> change { draft | name = typed }
            , text = draft.name
            , placeholder = Nothing
            , label = Input.labelAbove [ Font.semiBold ] (text "Name")
            }
        , Ui.option "Also counts as"
            (Ui.partChoices others draft.countsAs (\chosen -> change { draft | countsAs = chosen }))
        , Ui.muted words.effect
        , if name == "" then
            Ui.muted ("Give the " ++ words.noun ++ " a name to save it.")

          else if String.length name > 20 then
            Ui.muted "The name can have up to 20 characters."

          else if List.any (\other -> ArrowPart.normalize other.name == ArrowPart.normalize name) others then
            Ui.muted ("There already is a " ++ words.noun ++ " with this name.")

          else
            Ui.primaryButton (messages.savedType draft.what draft.replaced (ArrowPart.custom name (List.map .id draft.countsAs))) ("Save " ++ words.noun)
        , formButtons messages
            model
            { cancelled = { model | typeDraft = Nothing, deleting = False }
            , delete = Maybe.map (messages.deletedType draft.what) draft.replaced
            , question = words.deleting
            , label = "Delete " ++ words.noun
            }
        ]
