module Model exposing (ArrowDraft, ArrowForms, Draft, Model, Msg(..), NoteForm, NoteSubject(..), OpenRound, Page(..), PartDraft, Question(..), Setup, closeMenuId, currentRound, endNoteId, menuButtonId, nextArrow, nextBow, noArrowForms, numberedTypes, openPage, openRound, quivers, refreshRound, savedNoteId, shownEnd)

{-| The state of the app, and everything that can happen to it.
-}

import Arrow.Length as ArrowLength
import Arrow.Part exposing (Part, PartType)
import Arrow.Single exposing (SingleArrow, Tag)
import Arrow.Type exposing (ArrowType)
import Arrow.Weight as Weight
import Bow exposing (Bow)
import Bow.Accessory as Accessory exposing (Accessory)
import Browser.Dom as Dom
import Dict
import Distance exposing (Distance)
import Page.Equipment as EquipmentPage
import Page.FormatForm as FormatForm
import Page.NumberedArrows as NumberedPage
import Round exposing (Kind, Record, Spot)
import Round.CurrentEnd as CurrentEnd
import Round.Format exposing (Format)
import Route
import Store exposing (Store, TypeOf)
import Target exposing (Rules)
import Time exposing (Posix)
import Ui.DistanceField as DistanceField
import Ui.Theme exposing (Theme)
import Units exposing (Units)


type Msg
    = NoOp
    | WindowResize Int Int
    | ViewportResult Dom.Viewport
    | Ticked Posix
    | GotZone Time.Zone
    | PageChanged String
    | OpenedMenu
    | ClosedMenu
    | LeftMenu String
    | MenuChanged Bool
    | RoundsChanged String
    | SaveFailed
    | StartedRound Kind
    | CreatedRound Kind Posix
    | FormMsg FormatForm.Msg
    | SavedFormat Format
    | CreatedFormat Format Posix
    | DeletedFormat
    | ChoseRules Rules
    | ToggledSetup
    | TypedDistance DistanceField.Model
    | TypedSize String
    | UsedDistanceForAll Distance
    | UsedSizeForAll Float
    | Viewed Spot
    | RemovedArrow
    | ToggledDetails
    | TypedName (Maybe String)
    | SavedName
    | OpenedNote
    | TypedNote String
    | ChangedNoteForm (Maybe NoteForm)
    | SavedNote
    | AndContinued String Msg
    | ChoseArrowForNext ArrowType
    | ChoseArrow ArrowType
    | PickedArrow ArrowType
    | SelectedArrow Int
    | PickedSingle (Maybe Tag)
    | ChoseTracking Bool
    | ChoseLabels Bool
    | ChoseUnits Units
    | ChoseTheme Theme
    | ThemeChanged String
    | ChangedNumbered NumberedPage.Model
    | AddedSingles Int
    | CreatedSingles Int Posix
    | SavedSingle (Maybe String) SingleArrow
    | CreatedSingle (Maybe String) SingleArrow Posix
    | DeletedSingle String
    | UsedArrowForAll
    | EditedArrow (Maybe ArrowDraft)
    | EditedPart (Maybe PartDraft)
    | SavedPart PartType
    | CreatedPart PartType Posix
    | DeletedPart Part PartType
    | SavedArrow ArrowType
    | CreatedArrow ArrowType Posix
    | DeletedArrow String
    | ChoseDefaultArrow (Maybe String)
    | ChangedEquipment EquipmentPage.Model
    | SavedBow (Maybe String) Bow
    | CreatedBow (Maybe String) Bow Posix
    | DeletedBow String
    | ChoseDefaultBow String
    | SavedType TypeOf (Maybe PartType) PartType
    | CreatedType TypeOf (Maybe PartType) PartType Posix
    | DeletedType TypeOf PartType
    | SavedAccessory (Maybe String) Accessory
    | CreatedAccessory (Maybe String) Accessory Posix
    | DeletedAccessory String
    | SavedPreset (Maybe String) Accessory.Preset (List String)
    | CreatedPreset (Maybe String) Accessory.Preset (List String) Posix
    | DeletedPreset String
    | ChoseBowForNext (Maybe String)
    | ChoseBow (Maybe String)
    | UsedBowForAll
    | AttachedPreset Bow.Shot
    | ChosePreset Bow.Shot
    | CurrentEndMsg CurrentEnd.Msg
    | FinishedEnd
    | OpenedEnd Int
    | CancelledEdit
    | Asked Question
    | CancelledQuestion
    | FinishedRound
    | ReopenedRound
    | DeletedRound
    | Exported
    | DownloadedUnreadable
    | AskedImport
    | PickedFile String


{-| `arrow` and `bow` are chosen for the next new round instead of the defaults.
That can also be no bow. `unreadable` is what was stored, if
the app could not read it.
-}
type alias Model =
    { viewport : Maybe Dom.Viewport
    , now : Posix
    , zone : Time.Zone
    , store : Store
    , page : Page
    , arrow : Maybe ArrowType
    , bow : Maybe (Maybe String)
    , confirming : Maybe Question
    , menu : Bool
    , imported : Maybe String
    , unreadable : Maybe String
    , saveFailed : Bool
    , theme : Theme
    }


type Page
    = Home
    | FinishedRounds
    | SettingsPage
    | NewRound
    | BuildPage Draft
    | ArrowsPage ArrowForms
    | NumberedPage NumberedPage.Model
    | EquipmentPage EquipmentPage.Model
    | RoundPage OpenRound


{-| A type of arrow being added, or changed if it has an id. The
measures are as typed.
-}
type alias ArrowDraft =
    { id : Maybe String
    , name : String
    , diameter : String
    , length : String
    , lengthUnit : ArrowLength.Unit
    , spine : String
    , weight : String
    , weightUnit : Weight.Unit
    , tipWeight : String
    , tipWeightUnit : Weight.Unit
    , shaft : Maybe PartType
    , tip : Maybe PartType
    , fletching : Maybe PartType
    }


{-| A type of shaft, tip or fletching being added, or changed if there is one that
it replaces.
-}
type alias PartDraft =
    { part : Part
    , replaced : Maybe PartType
    , name : String
    , countsAs : List PartType
    }


{-| The form for a part is shown first. After that the one for arrows continues.
-}
type alias ArrowForms =
    { arrow : Maybe ArrowDraft
    , part : Maybe PartDraft
    }


{-| A prescribed round being made, or changed if it has an id.
-}
type alias Draft =
    { id : Maybe String
    , form : FormatForm.Model
    }


{-| `rules`, `bow` and `note` are those of the end on the target. The first two can be
changed while `setup` is there. `viewing` is which arrows to show once all ends are shot.
`naming` is a new name as typed.
-}
type alias OpenRound =
    { id : String
    , rules : Rules
    , bow : Maybe Bow.Shot
    , currentEnd : CurrentEnd.Model
    , editing : Maybe Editing
    , setup : Maybe Setup
    , viewing : Maybe Spot
    , note : String
    , showNote : Bool
    , noteForm : Maybe NoteForm
    , showDetails : Bool
    , naming : Maybe String
    }


{-| For the note of the round or a saved end, once that is chosen.
-}
type alias NoteForm =
    { subject : NoteSubject
    , note : String
    }


type NoteSubject
    = WholeRound
    | SavedEnd Int
    | EndToChoose


{-| The distance and size as typed.
-}
type alias Setup =
    { distance : DistanceField.Model
    , size : String
    }


{-| While a saved end is open on the target, the end that was being shot waits
in `resume`, with its rules, bow and note.
-}
type alias Editing =
    { endNumber : Int
    , resume : CurrentEnd.Model
    , resumeRules : Rules
    , resumeBow : Maybe Bow.Shot
    , resumeNote : String
    }


type Question
    = FinishRound
    | DeleteRound
    | DeleteFormat
    | DeleteArrow
    | DeletePart


noArrowForms : ArrowForms
noArrowForms =
    { arrow = Nothing, part = Nothing }


openRound : Store -> Record -> OpenRound
openRound store record =
    { id = record.id
    , rules = record.rules
    , bow = record.bow
    , currentEnd = CurrentEnd.fromPlaced record.rules (quivers store record) record.arrow (Round.arrowLimit record.kind (Round.nextEnd record)) record.currentEnd
    , editing = Nothing
    , setup = Nothing
    , viewing = Nothing
    , note = record.note
    , showNote = False
    , noteForm = Nothing
    , showDetails = False
    , naming = Nothing
    }


{-| Ready for the next end, with the forms that do not belong to an end as they were.
-}
refreshRound : Store -> Record -> OpenRound -> OpenRound
refreshRound store record open =
    let
        fresh =
            openRound store record
    in
    { fresh | noteForm = open.noteForm, showDetails = open.showDetails, naming = open.naming }


{-| The numbered arrows of each type that could be used.
-}
quivers : Store -> Record -> List CurrentEnd.Quiver
quivers store record =
    if record.tracksSingles then
        numberedTypes store record

    else
        []


numberedTypes : Store -> Record -> List CurrentEnd.Quiver
numberedTypes store record =
    let
        inRound =
            Round.shownArrows False record
    in
    inRound
        ++ List.filter (\arrow -> not (List.member arrow inRound)) (Store.arrowChoices store)
        |> List.map (\arrow -> CurrentEnd.Quiver arrow (Store.singlesFor store arrow))
        |> List.filter (.singles >> List.isEmpty >> not)


{-| The number of the end on the target.
-}
shownEnd : OpenRound -> Record -> Int
shownEnd open record =
    Maybe.map .endNumber open.editing
        |> Maybe.withDefault (Round.nextEnd record)


{-| The round on the page, if there is one.
-}
currentRound : Model -> Maybe ( OpenRound, Record )
currentRound model =
    case model.page of
        RoundPage open ->
            Dict.get open.id model.store.rounds |> Maybe.map (Tuple.pair open)

        _ ->
            Nothing


{-| An unknown address, or that of something deleted, goes to the home page.
-}
openPage : String -> Model -> Model
openPage url model =
    let
        page =
            if url == Route.newRoundUrl then
                NewRound

            else if url == Route.finishedUrl then
                FinishedRounds

            else if url == Route.settingsUrl then
                SettingsPage

            else if url == Route.arrowsUrl then
                ArrowsPage noArrowForms

            else if url == Route.bowsUrl then
                EquipmentPage (EquipmentPage.init EquipmentPage.Bows)

            else if url == Route.accessoriesUrl then
                EquipmentPage (EquipmentPage.init EquipmentPage.Accessories)

            else if String.startsWith (Route.numberedUrl "") url then
                Dict.get (String.dropLeft (String.length (Route.numberedUrl "")) url) model.store.arrows
                    |> Maybe.map (.id >> NumberedPage.init >> NumberedPage)
                    |> Maybe.withDefault (ArrowsPage noArrowForms)

            else if url == Route.buildUrl then
                BuildPage { id = Nothing, form = FormatForm.blank model.store.units }

            else if String.startsWith (Route.editUrl "") url then
                Dict.get (String.dropLeft (String.length (Route.editUrl "")) url) model.store.formats
                    |> Maybe.map (\{ id, format } -> BuildPage { id = Just id, form = FormatForm.fromFormat model.store.units format })
                    |> Maybe.withDefault Home

            else if String.startsWith Route.roundPrefix url then
                Dict.get (String.dropLeft (String.length Route.roundPrefix) url) model.store.rounds
                    |> Maybe.map (openRound model.store >> RoundPage)
                    |> Maybe.withDefault Home

            else
                Home
    in
    { model | page = page, confirming = Nothing, imported = Nothing, arrow = Nothing, bow = Nothing }


nextBow : Model -> Maybe Bow.Shot
nextBow model =
    Store.bowFor model.store (Maybe.withDefault model.store.defaultBow model.bow)


{-| For the round that is about to start.
-}
nextArrow : Model -> ArrowType
nextArrow model =
    Maybe.withDefault (Store.defaultArrow model.store) model.arrow


menuButtonId : String
menuButtonId =
    "MenuButton"


closeMenuId : String
closeMenuId =
    "CloseMenu"


endNoteId : String
endNoteId =
    "EndNote"


savedNoteId : String
savedNoteId =
    "SavedNote"
