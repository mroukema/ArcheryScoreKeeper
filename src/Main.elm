module Main exposing (main)

import Arrow.Drawing as Arrow
import Arrow.Labels as ArrowLabels
import Arrow.Length as ArrowLength
import Arrow.Part as ArrowPart exposing (Part, PartType)
import Arrow.Single exposing (SingleArrow, Tag)
import Arrow.Type as ArrowType exposing (ArrowType)
import Bow exposing (Bow)
import Bow.Accessory as Accessory exposing (Accessory)
import Browser
import Browser.Dom as Dom
import Browser.Events exposing (onResize)
import Dict exposing (Dict)
import Distance exposing (Distance)
import Element exposing (Element, alignRight, alignTop, centerX, centerY, column, el, fill, height, htmlAttribute, link, maximum, none, padding, paddingXY, paragraph, px, row, shrink, spacing, text, width, wrappedRow)
import Element.Background as Background
import Element.Border as Border
import Element.Events
import Element.Font as Font
import Element.Input as Input
import Element.Region as Region
import Html exposing (Html)
import Html.Attributes as HtmlAttr
import Html.Events
import Json.Decode as Decode
import Page.Equipment as EquipmentPage
import Page.FormatForm as FormatForm
import Page.NumberedArrows as NumberedPage
import Ports
import Round.CurrentEnd as CurrentEnd
import Round.Format as Format exposing (Format)
import Round.Scorecard as Scorecard exposing (End)
import Rounds exposing (CustomAccessory, CustomArrow, CustomBow, CustomFormat, CustomPreset, CustomSingle, Kind(..), Record, Store, TypeOf(..))
import Svg exposing (Svg)
import Target exposing (Face, Rules)
import Task
import Time exposing (Posix)
import Ui
import Ui.DistanceField as DistanceField
import Ui.SizeField as SizeField
import Ui.Theme as Theme exposing (Theme)
import Units exposing (Units)



-- Init


main : Program Flags Model Msg
main =
    Browser.element
        { init = init
        , subscriptions = subscriptions
        , update = update
        , view = view
        }


{-| `saved` is the stored rounds, `legacy` what earlier versions of the app
stored. `page` is the part of the address from the # on.
-}
type alias Flags =
    { saved : Maybe String
    , legacy : Maybe String
    , theme : Maybe String
    , page : String
    , menu : Bool
    , now : Int
    }


init : Flags -> ( Model, Cmd Msg )
init flags =
    let
        now =
            Time.millisToPosix flags.now

        empty =
            { viewport = Nothing
            , now = now
            , zone = Time.utc
            , store = Rounds.empty
            , page = Home
            , menu = flags.menu
            , arrow = Nothing
            , bow = Nothing
            , confirming = Nothing
            , imported = Nothing
            , unreadable = Nothing
            , saveFailed = False
            , theme = Theme.fromId (Maybe.withDefault "" flags.theme)
            }

        ( model, cmd ) =
            case ( Maybe.map Rounds.decode flags.saved, flags.saved ) of
                ( Just (Ok store), _ ) ->
                    ( { empty | store = store }, Cmd.none )

                ( Just (Err _), Just saved ) ->
                    ( { empty | unreadable = Just saved }, Ports.keepUnreadable saved )

                _ ->
                    case Maybe.andThen (Rounds.fromLegacy now) flags.legacy of
                        Just record ->
                            saveRecord record empty

                        Nothing ->
                            ( empty, Cmd.none )
    in
    ( openPage flags.page model
    , Cmd.batch [ cmd, getViewport, Task.perform GotZone Time.here ]
    )



-- Model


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


{-| A type of arrow being added, or changed if it has an id. The diameter and
length are as typed.
-}
type alias ArrowDraft =
    { id : Maybe String
    , name : String
    , diameter : String
    , length : String
    , lengthUnit : ArrowLength.Unit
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


noArrowForms : ArrowForms
noArrowForms =
    { arrow = Nothing, part = Nothing }


{-| A prescribed round being made, or changed if it has an id.
-}
type alias Draft =
    { id : Maybe String
    , form : FormatForm.Model
    }


{-| `rules` and `bow` are those of the end on the target. They can be changed while
`setup` is there. `viewing` is which arrows to show once all ends are shot.
-}
type alias OpenRound =
    { id : String
    , rules : Rules
    , bow : Maybe Bow.Shot
    , currentEnd : CurrentEnd.Model
    , editing : Maybe Editing
    , setup : Maybe Setup
    , viewing : Maybe Spot
    }


{-| The distance and size as typed.
-}
type alias Setup =
    { distance : DistanceField.Model
    , size : String
    }


{-| A target of a size at a distance.
-}
type alias Spot =
    { face : Face
    , distance : Maybe Distance
    , size : Maybe Float
    }


{-| While a saved end is open on the target, the end that was being shot waits
in `resume`, with its rules and bow.
-}
type alias Editing =
    { endNumber : Int
    , resume : CurrentEnd.Model
    , resumeRules : Rules
    , resumeBow : Maybe Bow.Shot
    }


type Question
    = FinishRound
    | DeleteRound
    | DeleteFormat
    | DeleteArrow
    | DeletePart


openRound : Store -> Record -> OpenRound
openRound store record =
    { id = record.id
    , rules = record.rules
    , bow = record.bow
    , currentEnd = CurrentEnd.fromPlaced record.rules (quivers store record) record.arrow (Rounds.arrowLimit record.kind (nextEnd record)) record.currentEnd
    , editing = Nothing
    , setup = Nothing
    , viewing = Nothing
    }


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
            shownArrows False record
    in
    inRound
        ++ List.filter (\arrow -> not (List.member arrow inRound)) (Rounds.arrowChoices store)
        |> List.map (\arrow -> CurrentEnd.Quiver arrow (Rounds.singlesFor store arrow))
        |> List.filter (.singles >> List.isEmpty >> not)


{-| The number of the end being shot.
-}
nextEnd : Record -> Int
nextEnd record =
    Dict.size record.scorecard + 1


{-| The number of the end on the target.
-}
shownEnd : OpenRound -> Record -> Int
shownEnd open record =
    Maybe.map .endNumber open.editing
        |> Maybe.withDefault (nextEnd record)


{-| The round on the page, if there is one.
-}
currentRound : Model -> Maybe ( OpenRound, Record )
currentRound model =
    case model.page of
        RoundPage open ->
            Dict.get open.id model.store.rounds |> Maybe.map (Tuple.pair open)

        _ ->
            Nothing



-- Pages


roundPrefix : String
roundPrefix =
    "#round/"


roundUrl : String -> String
roundUrl id =
    roundPrefix ++ id


homeUrl : String
homeUrl =
    "#"


finishedUrl : String
finishedUrl =
    "#finished"


settingsUrl : String
settingsUrl =
    "#settings"


newRoundUrl : String
newRoundUrl =
    "#new"


arrowsUrl : String
arrowsUrl =
    "#arrows"


bowsUrl : String
bowsUrl =
    "#bows"


accessoriesUrl : String
accessoriesUrl =
    "#accessories"


numberedUrl : String -> String
numberedUrl id =
    arrowsUrl ++ "/" ++ id


buildUrl : String
buildUrl =
    "#build"


editUrl : String -> String
editUrl id =
    buildUrl ++ "/" ++ id


{-| An unknown address, or that of something deleted, goes to the home page.
-}
openPage : String -> Model -> Model
openPage url model =
    let
        page =
            if url == newRoundUrl then
                NewRound

            else if url == finishedUrl then
                FinishedRounds

            else if url == settingsUrl then
                SettingsPage

            else if url == arrowsUrl then
                ArrowsPage noArrowForms

            else if url == bowsUrl then
                EquipmentPage (EquipmentPage.init EquipmentPage.Bows)

            else if url == accessoriesUrl then
                EquipmentPage (EquipmentPage.init EquipmentPage.Accessories)

            else if String.startsWith (numberedUrl "") url then
                Dict.get (String.dropLeft (String.length (numberedUrl "")) url) model.store.arrows
                    |> Maybe.map (.id >> NumberedPage.init >> NumberedPage)
                    |> Maybe.withDefault (ArrowsPage noArrowForms)

            else if url == buildUrl then
                BuildPage { id = Nothing, form = FormatForm.blank model.store.units }

            else if String.startsWith (editUrl "") url then
                Dict.get (String.dropLeft (String.length (editUrl "")) url) model.store.formats
                    |> Maybe.map (\{ id, format } -> BuildPage { id = Just id, form = FormatForm.fromFormat model.store.units format })
                    |> Maybe.withDefault Home

            else if String.startsWith roundPrefix url then
                Dict.get (String.dropLeft (String.length roundPrefix) url) model.store.rounds
                    |> Maybe.map (openRound model.store >> RoundPage)
                    |> Maybe.withDefault Home

            else
                Home
    in
    { model | page = page, confirming = Nothing, imported = Nothing, arrow = Nothing, bow = Nothing }



-- Update


update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    case msg of
        WindowResize _ _ ->
            ( model, getViewport )

        ViewportResult viewport ->
            ( { model | viewport = Just viewport }, Cmd.none )

        Ticked now ->
            ( { model | now = now }, Cmd.none )

        GotZone zone ->
            ( { model | zone = zone }, Cmd.none )

        OpenedMenu ->
            if model.menu then
                ( model, Cmd.none )

            else
                ( { model | menu = True }, Cmd.batch [ Ports.openMenu (), focusOn closeMenuId ] )

        ClosedMenu ->
            if model.menu then
                ( { model | menu = False }, Cmd.batch [ Ports.closeMenu (), focusOn menuButtonId ] )

            else
                ( model, Cmd.none )

        LeftMenu url ->
            if model.menu then
                ( { model | menu = False }, Ports.leaveMenu url )

            else
                ( model, Cmd.none )

        MenuChanged isOpen ->
            ( { model | menu = isOpen }
            , if isOpen == model.menu then
                Cmd.none

              else if isOpen then
                focusOn closeMenuId

              else
                focusOn menuButtonId
            )

        PageChanged url ->
            ( openPage url model, scrollToTop )

        RoundsChanged json ->
            case Rounds.decode json of
                Ok store ->
                    let
                        changed =
                            { model | store = store }
                    in
                    ( case model.page of
                        RoundPage { id } ->
                            if Dict.get id store.rounds == Dict.get id model.store.rounds && store.singles == model.store.singles then
                                changed

                            else
                                openPage (roundUrl id) changed

                        _ ->
                            changed
                    , Cmd.none
                    )

                Err _ ->
                    ( model, Cmd.none )

        SaveFailed ->
            ( { model | saveFailed = True }, Cmd.none )

        StartedRound kind ->
            ( model, Task.perform (CreatedRound kind) Time.now )

        CreatedRound kind now ->
            -- A double tap should not start two rounds.
            if model.page == NewRound && Rounds.allowsArrow kind (nextArrow model) && Rounds.allowsBow kind (nextBow model) then
                let
                    record =
                        Rounds.new now (lastFreeRules model.store) (nextArrow model) (nextBow model) kind

                    ( saved, cmd ) =
                        saveRecord record { model | now = now }
                in
                ( { saved | page = RoundPage (openRound model.store record) }
                , Cmd.batch [ cmd, Ports.replacePage (roundUrl record.id) ]
                )

            else
                ( model, Cmd.none )

        FormMsg formMsg ->
            case model.page of
                BuildPage draft ->
                    ( { model | page = BuildPage { draft | form = FormatForm.update formMsg draft.form } }, Cmd.none )

                _ ->
                    ( model, Cmd.none )

        SavedFormat format ->
            ( model, Task.perform (CreatedFormat format) Time.now )

        CreatedFormat format now ->
            case model.page of
                BuildPage { id } ->
                    let
                        custom =
                            { id = Maybe.withDefault (String.fromInt (Time.posixToMillis now)) id
                            , updated = now
                            , format = format
                            }
                    in
                    saveFormats (Dict.insert custom.id custom model.store.formats) model

                _ ->
                    ( model, Cmd.none )

        DeletedFormat ->
            case model.page of
                BuildPage { id } ->
                    saveFormats (Dict.remove (Maybe.withDefault "" id) model.store.formats) model

                _ ->
                    ( model, Cmd.none )

        ChoseRules rules ->
            withRound model <|
                \open record ->
                    let
                        setup =
                            if rules.face == open.rules.face then
                                open.setup

                            else
                                Maybe.map (\typed -> { typed | size = SizeField.fromSize rules.size }) open.setup
                    in
                    if record.kind == Free then
                        saveCurrentEnd { open | rules = rules, setup = setup, currentEnd = CurrentEnd.rescore rules open.currentEnd } record model

                    else
                        ( model, Cmd.none )

        ToggledSetup ->
            withRound model <|
                \open _ ->
                    ( { model
                        | page =
                            RoundPage
                                { open
                                    | setup =
                                        if open.setup == Nothing then
                                            Just { distance = DistanceField.fromDistance (Units.distance model.store.units) open.rules.distance, size = SizeField.fromSize open.rules.size }

                                        else
                                            Nothing
                                }
                      }
                    , Cmd.none
                    )

        TypedDistance typed ->
            withRound model <|
                \open record ->
                    let
                        rules =
                            open.rules

                        -- Keep the last good distance until this is one too.
                        distance =
                            DistanceField.toDistance typed
                                |> Result.withDefault rules.distance
                    in
                    if Rounds.distanceIsOpen record.kind (shownEnd open record) then
                        saveCurrentEnd { open | setup = Maybe.map (\setup -> { setup | distance = typed }) open.setup, rules = { rules | distance = distance } } record model

                    else
                        ( model, Cmd.none )

        TypedSize typed ->
            withRound model <|
                \open record ->
                    let
                        previous =
                            open.rules

                        -- Keep the last good size until this is one too.
                        rules =
                            { previous | size = SizeField.toSize typed |> Result.withDefault previous.size }
                    in
                    if Rounds.sizeIsOpen record.kind (shownEnd open record) then
                        saveCurrentEnd
                            { open
                                | setup = Maybe.map (\setup -> { setup | size = typed }) open.setup
                                , rules = rules
                                , currentEnd = CurrentEnd.rescore rules open.currentEnd
                            }
                            record
                            model

                    else
                        ( model, Cmd.none )

        UsedSizeForAll size ->
            withRound model <|
                \open record ->
                    saveRecord { record | scorecard = Dict.map (setSize record.kind open.rules.face size) record.scorecard } model

        UsedDistanceForAll distance ->
            withRound model <|
                \_ record ->
                    saveRecord { record | scorecard = Dict.map (setDistance record.kind distance) record.scorecard } model

        Viewed spot ->
            withRound model <|
                \open _ ->
                    ( { model | page = RoundPage { open | viewing = Just spot } }, Cmd.none )

        ChoseArrowForNext arrow ->
            ( { model | arrow = Just arrow }, Cmd.none )

        ChoseArrow arrow ->
            withRound model <|
                \open record ->
                    let
                        currentEnd =
                            open.currentEnd
                    in
                    if not (Rounds.arrowsAreOpen record && Rounds.allowsArrow record.kind arrow) || open.editing /= Nothing then
                        ( model, Cmd.none )

                    else if Rounds.arrowsCanMix record then
                        saveCurrentEnd { open | currentEnd = { currentEnd | next = arrow } } record model

                    else
                        saveCurrentEnd { open | currentEnd = CurrentEnd.useForAll open.rules arrow currentEnd } record model

        PickedArrow arrow ->
            withRound model <|
                \open record ->
                    if Rounds.arrowsCanMix record && not record.finished then
                        saveCurrentEnd { open | currentEnd = CurrentEnd.chooseArrow open.rules arrow open.currentEnd } record model

                    else
                        ( model, Cmd.none )

        SelectedArrow index ->
            withRound model <|
                \open _ ->
                    ( { model | page = RoundPage { open | currentEnd = CurrentEnd.selectArrow index open.currentEnd } }, Cmd.none )

        PickedSingle single ->
            withRound model <|
                \open record ->
                    if record.finished then
                        ( model, Cmd.none )

                    else
                        saveCurrentEnd { open | currentEnd = CurrentEnd.chooseSingle single open.currentEnd } record model

        ChoseTracking tracks ->
            withRound model <|
                \open record ->
                    let
                        changed =
                            { record | tracksSingles = tracks }
                    in
                    saveRecord changed
                        { model | page = RoundPage { open | currentEnd = CurrentEnd.withQuivers (quivers model.store changed) open.currentEnd } }

        ChoseTheme theme ->
            ( { model | theme = theme }, Ports.saveTheme (Theme.id theme) )

        ThemeChanged theme ->
            ( { model | theme = Theme.fromId theme }, Cmd.none )

        ChoseUnits units ->
            let
                store =
                    model.store
            in
            saveStore { store | units = units } model

        ChoseLabels shown ->
            let
                store =
                    model.store
            in
            saveStore { store | showLabels = shown } model

        ChangedNumbered page ->
            case model.page of
                NumberedPage _ ->
                    ( { model | page = NumberedPage page }, Cmd.none )

                _ ->
                    ( model, Cmd.none )

        AddedSingles count ->
            ( model, Task.perform (CreatedSingles count) Time.now )

        CreatedSingles count now ->
            case model.page of
                NumberedPage { set } ->
                    if List.isEmpty (Rounds.singlesOf set model.store) then
                        saveStore (Rounds.addSingles now set count model.store) model

                    else
                        ( model, Cmd.none )

                _ ->
                    ( model, Cmd.none )

        SavedSingle id single ->
            ( model, Task.perform (CreatedSingle id single) Time.now )

        CreatedSingle maybeId single now ->
            case model.page of
                NumberedPage page ->
                    if page.draft == Nothing then
                        ( model, Cmd.none )

                    else
                        let
                            id =
                                Maybe.withDefault (page.set ++ "-" ++ String.fromInt (Time.posixToMillis now)) maybeId
                        in
                        saveStore (Rounds.saveSingle (CustomSingle id now page.set single) model.store)
                            { model | page = NumberedPage { page | draft = Nothing } }

                _ ->
                    ( model, Cmd.none )

        DeletedSingle id ->
            case model.page of
                NumberedPage page ->
                    saveStore (Rounds.removeSingle id model.store)
                        { model | page = NumberedPage { page | draft = Nothing, deleting = False } }

                _ ->
                    ( model, Cmd.none )

        UsedArrowForAll ->
            withRound model <|
                \open record ->
                    let
                        tags =
                            if record.tracksSingles then
                                Rounds.singlesFor model.store open.currentEnd.next

                            else
                                []
                    in
                    if Rounds.arrowsCanMix record && not record.finished && open.editing == Nothing then
                        saveRecord (Rounds.useForAll tags open.currentEnd.next record)
                            { model | page = RoundPage { open | currentEnd = CurrentEnd.useForAll open.rules open.currentEnd.next open.currentEnd } }

                    else
                        ( model, Cmd.none )

        EditedArrow draft ->
            case model.page of
                ArrowsPage _ ->
                    ( { model | page = ArrowsPage { arrow = draft, part = Nothing }, confirming = Nothing }, Cmd.none )

                _ ->
                    ( model, Cmd.none )

        SavedArrow arrow ->
            ( model, Task.perform (CreatedArrow arrow) Time.now )

        CreatedArrow arrow now ->
            case openArrowDraft model of
                Just draft ->
                    let
                        store =
                            model.store

                        id =
                            Maybe.withDefault (String.fromInt (Time.posixToMillis now)) draft.id
                    in
                    saveStore
                        { store
                            | arrows = Dict.insert id (CustomArrow id now arrow) store.arrows
                            , defaultArrow =
                                -- Someone's first own arrows are most likely the ones they use.
                                if Dict.isEmpty store.arrows then
                                    Just id

                                else
                                    store.defaultArrow
                        }
                        { model | page = ArrowsPage noArrowForms, confirming = Nothing }

                Nothing ->
                    ( model, Cmd.none )

        DeletedArrow id ->
            let
                store =
                    model.store
            in
            saveStore
                { store
                    | arrows = Dict.remove id store.arrows
                    , singles = Dict.filter (\_ item -> item.set /= id) store.singles
                    , defaultArrow =
                        if store.defaultArrow == Just id then
                            Nothing

                        else
                            store.defaultArrow
                }
                { model | page = ArrowsPage noArrowForms, confirming = Nothing }

        EditedPart draft ->
            case model.page of
                ArrowsPage forms ->
                    ( { model | page = ArrowsPage { forms | part = draft }, confirming = Nothing }, Cmd.none )

                _ ->
                    ( model, Cmd.none )

        SavedPart partType ->
            ( model, Task.perform (CreatedPart partType) Time.now )

        CreatedPart partType now ->
            case model.page of
                ArrowsPage forms ->
                    case forms.part of
                        Just { part, replaced } ->
                            saveStore (Rounds.savePart now part replaced partType model.store)
                                { model
                                    | page =
                                        ArrowsPage
                                            { arrow = Maybe.map (ArrowPart.set part (Just partType)) forms.arrow
                                            , part = Nothing
                                            }
                                    , confirming = Nothing
                                }

                        Nothing ->
                            ( model, Cmd.none )

                _ ->
                    ( model, Cmd.none )

        DeletedPart part partType ->
            saveStore (Rounds.removePart part partType model.store)
                { model | page = ArrowsPage noArrowForms, confirming = Nothing }

        ChoseDefaultArrow id ->
            let
                store =
                    model.store
            in
            saveStore { store | defaultArrow = id } model

        ChangedEquipment page ->
            ( changeEquipment (always page) model, Cmd.none )

        SavedBow id bow ->
            ( model, Task.perform (CreatedBow id bow) Time.now )

        CreatedBow maybeId bow now ->
            case model.page of
                EquipmentPage page ->
                    if page.draft == Nothing then
                        ( model, Cmd.none )

                    else
                        let
                            id =
                                Maybe.withDefault (String.fromInt (Time.posixToMillis now)) maybeId
                        in
                        saveStore (Rounds.saveBow (CustomBow id now bow) model.store) (closeForms model)

                _ ->
                    ( model, Cmd.none )

        DeletedBow id ->
            saveStore (Rounds.removeBow id model.store) (closeForms model)

        ChoseDefaultBow id ->
            let
                store =
                    model.store
            in
            saveStore { store | defaultBow = Just id } model

        SavedType what replaced partType ->
            ( model, Task.perform (CreatedType what replaced partType) Time.now )

        CreatedType what replaced partType now ->
            let
                -- It is most likely for the bow or accessory being added.
                choose page =
                    case what of
                        BowCategory ->
                            { page | draft = Maybe.map (\draft -> { draft | category = Just partType }) page.draft }

                        AccessoryType ->
                            { page | accessory = Maybe.map (\draft -> { draft | accessory = withKind draft.accessory }) page.accessory }

                withKind accessory =
                    { accessory | kind = Just partType }
            in
            saveStore (Rounds.saveType now what replaced partType model.store)
                (changeEquipment (choose >> (\page -> { page | typeDraft = Nothing, deleting = False })) model)

        DeletedType what partType ->
            saveStore (Rounds.removeType what partType model.store) (closeForms model)

        SavedAccessory id accessory ->
            ( model, Task.perform (CreatedAccessory id accessory) Time.now )

        CreatedAccessory maybeId accessory now ->
            case model.page of
                EquipmentPage page ->
                    if page.accessory == Nothing then
                        ( model, Cmd.none )

                    else
                        let
                            id =
                                Maybe.withDefault (String.fromInt (Time.posixToMillis now)) maybeId

                            -- It is most likely for the bow being added or changed.
                            attach draft =
                                { draft | accessories = draft.accessories ++ [ id ] }

                            attached =
                                if page.preset == Nothing then
                                    { page | draft = Maybe.map attach page.draft }

                                else
                                    { page | preset = Maybe.map attach page.preset }
                        in
                        saveStore (Rounds.saveAccessory (CustomAccessory id now accessory) model.store)
                            { model | page = EquipmentPage { attached | accessory = Nothing, deleting = False } }

                _ ->
                    ( model, Cmd.none )

        DeletedAccessory id ->
            saveStore (Rounds.removeAccessory id model.store) (closeForms model)

        SavedPreset id preset bows ->
            ( model, Task.perform (CreatedPreset id preset bows) Time.now )

        CreatedPreset maybeId preset bows now ->
            case model.page of
                EquipmentPage page ->
                    if page.preset == Nothing then
                        ( model, Cmd.none )

                    else
                        let
                            id =
                                Maybe.withDefault (String.fromInt (Time.posixToMillis now)) maybeId

                            -- The bow being edited may not be saved yet.
                            use draft =
                                { draft | accessories = preset.accessories, presets = List.filter ((/=) id) draft.presets ++ [ id ] }
                        in
                        saveStore (Rounds.savePreset (CustomPreset id now preset) bows model.store)
                            { model | page = EquipmentPage { page | draft = Maybe.map use page.draft, preset = Nothing, deleting = False } }

                _ ->
                    ( model, Cmd.none )

        DeletedPreset id ->
            let
                remove draft =
                    { draft | presets = List.filter ((/=) id) draft.presets }
            in
            saveStore (Rounds.removePreset id model.store)
                (changeEquipment (\page -> { page | draft = Maybe.map remove page.draft, preset = Nothing, deleting = False }) model)

        ChoseBowForNext id ->
            ( { model | bow = Just id }, Cmd.none )

        ChoseBow id ->
            withRound model <|
                \open record ->
                    let
                        bow =
                            Rounds.bowFor model.store id
                    in
                    if record.finished || not (Rounds.allowsBow record.kind bow) then
                        ( model, Cmd.none )

                    else if record.kind == Free || (open.editing == Nothing && Maybe.map .id bow == Maybe.map .id record.bow) then
                        -- The same bow can have other accessories from now on.
                        saveCurrentEnd { open | bow = bow } record model

                    else if open.editing == Nothing then
                        saveRecord (Rounds.useBowForAll bow record) { model | page = RoundPage { open | bow = bow } }

                    else
                        ( model, Cmd.none )

        AttachedPreset bow ->
            saveStore (Rounds.attach model.now bow model.store) model

        ChosePreset bow ->
            withRound model <|
                \open record ->
                    if record.finished || not (Rounds.allowsBow record.kind (Just bow)) then
                        ( model, Cmd.none )

                    else if open.editing /= Nothing then
                        -- Only what was on the bow for that end.
                        ( { model | page = RoundPage { open | bow = Just bow } }, Cmd.none )

                    else
                        saveRecord { record | bow = Just bow }
                            { model | page = RoundPage { open | bow = Just bow }, store = Rounds.attach model.now bow model.store }

        UsedBowForAll ->
            withRound model <|
                \open record ->
                    saveRecord (Rounds.useBowForAll open.bow record) model

        RemovedArrow ->
            withRound model <|
                \open record ->
                    saveCurrentEnd { open | currentEnd = CurrentEnd.removeArrow open.rules open.currentEnd } record model

        CurrentEndMsg currentEndMsg ->
            withRound model <|
                \open record ->
                    let
                        ( currentEnd, cmd ) =
                            CurrentEnd.update open.rules currentEndMsg open.currentEnd

                        ( saved, saveCmd ) =
                            saveCurrentEnd { open | currentEnd = currentEnd } record model
                    in
                    ( saved, Cmd.batch [ saveCmd, Cmd.map CurrentEndMsg cmd ] )

        FinishedEnd ->
            withRound model <|
                \open record ->
                    case ( CurrentEnd.finished open.currentEnd, open.editing ) of
                        ( Just shots, Just { endNumber, resume, resumeRules, resumeBow } ) ->
                            saveRecord
                                { record | scorecard = Dict.insert endNumber (Scorecard.endFromShots open.rules open.bow shots) record.scorecard }
                                { model | page = RoundPage { open | rules = resumeRules, bow = resumeBow, currentEnd = resume, editing = Nothing, setup = Nothing } }

                        ( Just shots, Nothing ) ->
                            let
                                added =
                                    { record
                                        | scorecard = Scorecard.addEnd (Scorecard.endFromShots open.rules open.bow shots) record.scorecard
                                        , rules = Rounds.nextRules record.kind (nextEnd record + 1) open.rules
                                        , currentEnd = []
                                    }
                            in
                            saveRecord added { model | page = RoundPage (openRound model.store added), confirming = Nothing }

                        ( Nothing, _ ) ->
                            ( model, Cmd.none )

        OpenedEnd endNumber ->
            withRound model <|
                \open record ->
                    case ( savedEnd endNumber record, open.editing ) of
                        ( Just ( { rules, bow }, placed ), Nothing ) ->
                            ( { model
                                | confirming = Nothing
                                , page =
                                    RoundPage
                                        { open
                                            | rules = rules
                                            , bow = bow
                                            , currentEnd = CurrentEnd.fromPlaced rules (quivers model.store record) record.arrow (Rounds.arrowLimit record.kind endNumber) placed
                                            , editing = Just { endNumber = endNumber, resume = open.currentEnd, resumeRules = open.rules, resumeBow = open.bow }
                                            , setup = Nothing
                                        }
                              }
                            , scrollToTop
                            )

                        _ ->
                            ( model, Cmd.none )

        CancelledEdit ->
            withRound model <|
                \open _ ->
                    case open.editing of
                        Just { resume, resumeRules, resumeBow } ->
                            ( { model | page = RoundPage { open | rules = resumeRules, bow = resumeBow, currentEnd = resume, editing = Nothing, setup = Nothing } }, Cmd.none )

                        Nothing ->
                            ( model, Cmd.none )

        Asked question ->
            ( { model | confirming = Just question }, Cmd.none )

        CancelledQuestion ->
            ( { model | confirming = Nothing }, Cmd.none )

        FinishedRound ->
            withRound model <|
                \_ record ->
                    saveRecord { record | finished = True } { model | confirming = Nothing }
                        |> Tuple.mapSecond (\cmd -> Cmd.batch [ cmd, scrollToTop ])

        ReopenedRound ->
            withRound model <|
                \_ record ->
                    let
                        reopened =
                            { record | finished = False }
                    in
                    saveRecord reopened { model | page = RoundPage (openRound model.store reopened), confirming = Nothing }
                        |> Tuple.mapSecond (\cmd -> Cmd.batch [ cmd, scrollToTop ])

        DeletedRound ->
            withRound model <|
                \_ record ->
                    saveRounds (Dict.remove record.id model.store.rounds) { model | page = Home, confirming = Nothing }
                        |> Tuple.mapSecond (\cmd -> Cmd.batch [ cmd, Ports.replacePage "#" ])

        Exported ->
            ( model
            , Ports.download
                { name = "archery-rounds-" ++ fileDate model.zone model.now ++ ".json"
                , contents = Rounds.encode model.store
                }
            )

        DownloadedUnreadable ->
            ( model
            , case model.unreadable of
                Just contents ->
                    Ports.download { name = "archery-rounds-unreadable.json", contents = contents }

                Nothing ->
                    Cmd.none
            )

        AskedImport ->
            ( { model | imported = Nothing }, Ports.pickFile () )

        PickedFile contents ->
            case Rounds.decode contents of
                Ok incoming ->
                    let
                        merged =
                            Rounds.merge incoming model.store
                    in
                    saveStore merged.store { model | imported = Just (describeImport merged) }

                Err Rounds.NewerVersion ->
                    ( { model | imported = Just "That file was made by a newer version of this app. Close and reopen the app to update it, then import again." }, Cmd.none )

                Err Rounds.Unreadable ->
                    ( { model | imported = Just "That file could not be read, so nothing was imported. Choose a file made with Export." }, Cmd.none )

        NoOp ->
            ( model, Cmd.none )


{-| Do something with the round on the page. Messages that arrive after leaving
it are ignored.
-}
withRound : Model -> (OpenRound -> Record -> ( Model, Cmd Msg )) -> ( Model, Cmd Msg )
withRound model change =
    case currentRound model of
        Just ( open, record ) ->
            change open record

        Nothing ->
            ( model, Cmd.none )


{-| A saved end and where its arrows are, if it can be changed.
-}
savedEnd : Int -> Record -> Maybe ( End, List ArrowType.Placed )
savedEnd endNumber record =
    Dict.get endNumber record.scorecard
        |> Maybe.andThen (\end -> Maybe.map (Tuple.pair end) (Scorecard.placed end))


openArrowDraft : Model -> Maybe ArrowDraft
openArrowDraft model =
    case model.page of
        ArrowsPage { arrow } ->
            arrow

        _ ->
            Nothing


closeForms : Model -> Model
closeForms =
    changeEquipment (.section >> EquipmentPage.init)


changeEquipment : (EquipmentPage.Model -> EquipmentPage.Model) -> Model -> Model
changeEquipment change model =
    case model.page of
        EquipmentPage page ->
            { model | page = EquipmentPage (change page) }

        _ ->
            model


nextBow : Model -> Maybe Bow.Shot
nextBow model =
    Rounds.bowFor model.store (Maybe.withDefault model.store.defaultBow model.bow)


{-| For the round that is about to start.
-}
nextArrow : Model -> ArrowType
nextArrow model =
    Maybe.withDefault (Rounds.defaultArrow model.store) model.arrow


{-| The ends on this target are scored again. A prescribed size stays as it is.
-}
setSize : Kind -> Face -> Float -> Int -> End -> End
setSize kind face size endNumber end =
    let
        rules =
            end.rules
    in
    if rules.face == face && Rounds.sizeIsOpen kind endNumber then
        Scorecard.withRules { rules | size = Just size } end

    else
        end


{-| A prescribed distance stays as it is.
-}
setDistance : Kind -> Distance -> Int -> End -> End
setDistance kind distance endNumber end =
    let
        rules =
            end.rules
    in
    if Rounds.distanceIsOpen kind endNumber then
        { end | rules = { rules | distance = Just distance } }

    else
        end


{-| What the last free shoot was shot on, to start the next one with.
-}
lastFreeRules : Store -> Rules
lastFreeRules store =
    Rounds.newestFirst store
        |> List.filter (\record -> record.kind == Free)
        |> List.head
        |> Maybe.map .rules
        |> Maybe.withDefault Target.defaultRules


getViewport : Cmd Msg
getViewport =
    Task.perform ViewportResult Dom.getViewport


scrollToTop : Cmd Msg
scrollToTop =
    Task.perform (\_ -> NoOp) (Dom.setViewport 0 0)


describeImport : Rounds.Merged -> String
describeImport merged =
    let
        describe noun { added, updated, unchanged } =
            List.filterMap
                (\( count, what ) ->
                    if count > 0 then
                        Just (plural count noun ++ " " ++ what)

                    else
                        Nothing
                )
                [ ( added, "added" ), ( updated, "updated" ), ( unchanged, "already here" ) ]

        parts =
            describe "round" merged.rounds ++ describe "prescribed round" merged.formats ++ describe "arrow type" merged.arrows ++ describe "arrow part" merged.parts ++ describe "numbered arrow" merged.singles ++ describe "bow" merged.bows ++ describe "bow category" merged.categories ++ describe "accessory" merged.accessories ++ describe "accessory type" merged.accessoryTypes ++ describe "preset" merged.presets
    in
    if List.isEmpty parts then
        "There is nothing in that file."

    else
        "Import done: " ++ String.join ", " parts ++ "."



-- Saving


{-| Show the changed end, and store it unless it is still being dragged. Changes
to an open saved end are not stored until they are saved.
-}
saveCurrentEnd : OpenRound -> Record -> Model -> ( Model, Cmd Msg )
saveCurrentEnd open record model =
    let
        changed =
            { record | rules = open.rules, bow = open.bow, currentEnd = CurrentEnd.placed open.currentEnd, arrow = open.currentEnd.next }

        shown =
            { model | page = RoundPage open }
    in
    if open.editing == Nothing && not (CurrentEnd.isDragging open.currentEnd) && changed /= record then
        saveRecord changed shown

    else
        ( shown, Cmd.none )


saveRecord : Record -> Model -> ( Model, Cmd Msg )
saveRecord record model =
    saveRounds (Dict.insert record.id { record | updated = model.now } model.store.rounds) model


saveRounds : Dict String Record -> Model -> ( Model, Cmd Msg )
saveRounds rounds model =
    let
        store =
            model.store
    in
    saveStore { store | rounds = rounds } model


{-| Then go back to where a round is started.
-}
saveFormats : Dict String CustomFormat -> Model -> ( Model, Cmd Msg )
saveFormats formats model =
    let
        store =
            model.store
    in
    saveStore { store | formats = formats } { model | page = NewRound, confirming = Nothing }
        |> Tuple.mapSecond (\cmd -> Cmd.batch [ cmd, Ports.replacePage newRoundUrl ])


saveStore : Store -> Model -> ( Model, Cmd Msg )
saveStore store model =
    ( { model | store = store, saveFailed = False }, Ports.saveRounds (Rounds.encode store) )



-- Subscriptions


subscriptions : Model -> Sub Msg
subscriptions model =
    Sub.batch
        [ onResize WindowResize
        , Time.every 10000 Ticked
        , Ports.pageChanged PageChanged
        , Ports.menuChanged MenuChanged
        , if model.menu then
            Browser.Events.onKeyDown (Decode.field "key" Decode.string |> Decode.andThen closesMenu)

          else
            Sub.none
        , Ports.roundsChanged RoundsChanged
        , Ports.themeChanged ThemeChanged
        , Ports.saveFailed (\_ -> SaveFailed)
        , Ports.pickedFile PickedFile
        , case model.page of
            RoundPage { currentEnd } ->
                Sub.map CurrentEndMsg (CurrentEnd.subscriptions currentEnd)

            _ ->
                Sub.none
        ]


closesMenu : String -> Decode.Decoder Msg
closesMenu key =
    if key == "Escape" then
        Decode.succeed ClosedMenu

    else
        Decode.fail "Another key"



-- View


view : Model -> Html Msg
view model =
    Element.layout
        [ Ui.background Ui.Page
        , Ui.font Ui.Ink
        , Font.size 16
        , Font.family [ Font.typeface "system-ui", Font.typeface "-apple-system", Font.typeface "Segoe UI", Font.typeface "Roboto", Font.sansSerif ]
        , if model.menu then
            Element.inFront (menuPanel model)

          else
            width fill
        ]
    <|
        case model.viewport of
            Nothing ->
                none

            Just { viewport } ->
                let
                    screen =
                        { width = floor viewport.width, height = floor viewport.height }
                in
                el
                    (width fill
                        :: (if model.menu then
                                -- Keyboards and screen readers then stay in the menu.
                                [ htmlAttribute (HtmlAttr.attribute "inert" "") ]

                            else
                                []
                           )
                    )
                <|
                    case ( model.page, currentRound model ) of
                        ( _, Just ( open, record ) ) ->
                            roundPage screen model open record

                        ( NewRound, _ ) ->
                            newRoundPage model

                        ( BuildPage draft, _ ) ->
                            buildPage model draft

                        ( ArrowsPage forms, _ ) ->
                            arrowsPage model forms

                        ( NumberedPage page, _ ) ->
                            numberedPage model page

                        ( EquipmentPage page, _ ) ->
                            equipmentPage model page

                        ( SettingsPage, _ ) ->
                            settingsPage model

                        ( FinishedRounds, _ ) ->
                            finishedPage model

                        _ ->
                            homePage model


type alias Screen =
    { width : Int
    , height : Int
    }


{-| A single column that does not get too wide to read.
-}
narrowPage : List (Element Msg) -> Element Msg
narrowPage =
    column [ width (fill |> maximum 560), centerX, padding 12, spacing 16 ]


saveWarning : Model -> Element Msg
saveWarning model =
    if model.saveFailed then
        Ui.notice
            [ paragraph [] [ text "This browser could not save your last change. Export your rounds under Settings before closing the app." ] ]

    else
        none


{-| The top of every page.
-}
topBar : Element Msg -> Element Msg
topBar content =
    row [ width fill, spacing 12 ]
        [ el [ width fill ] content
        , Input.button
            [ alignRight
            , paddingXY 0 12
            , Ui.font Ui.Accent
            , Ui.hoverFont Ui.AccentStrong
            , htmlAttribute (HtmlAttr.id menuButtonId)
            , htmlAttribute (HtmlAttr.attribute "aria-haspopup" "dialog")
            ]
            { onPress = Just OpenedMenu
            , label =
                row [ spacing 8 ]
                    [ column [ spacing 4, centerY ] (List.repeat 3 (el [ width (px 18), height (px 2), Ui.background Ui.Accent ] none))
                    , text "Menu"
                    ]
            }
        ]


backLink : String -> String -> Element Msg
backLink url name =
    topBar <|
        link [ paddingXY 0 12, Ui.font Ui.Accent, Ui.hoverFont Ui.AccentStrong ]
            { url = url, label = text ("‹ " ++ name) }


title : String -> Element msg
title content =
    paragraph [ Region.heading 1, Font.size 24, Font.bold ] [ text content ]



-- Menu


menuButtonId : String
menuButtonId =
    "MenuButton"


closeMenuId : String
closeMenuId =
    "CloseMenu"


focusOn : String -> Cmd Msg
focusOn id =
    Task.attempt (\_ -> NoOp) (Dom.focus id)


{-| On the right, in front of the page. Pressing beside it closes it.
-}
menuPanel : Model -> Element Msg
menuPanel model =
    let
        item url name isCurrent =
            link
                ([ width fill
                 , paddingXY 12 14
                 , Border.rounded 8
                 , Ui.font Ui.Accent
                 , Ui.hoverBackground Ui.Page
                 , htmlAttribute (Html.Events.preventDefaultOn "click" (Decode.succeed ( LeftMenu url, True )))
                 ]
                    ++ (if isCurrent then
                            [ Ui.background Ui.Page, Font.semiBold, htmlAttribute (HtmlAttr.attribute "aria-current" "page") ]

                        else
                            []
                       )
                )
                { url = url, label = text name }

        isSection section =
            case model.page of
                EquipmentPage page ->
                    page.section == section

                _ ->
                    False

        isArrows =
            case model.page of
                ArrowsPage _ ->
                    True

                NumberedPage _ ->
                    True

                _ ->
                    False
    in
    row [ width fill, height fill ]
        [ el [ width fill, height fill, Background.color (Element.rgba 0 0 0 0.5), Element.Events.onClick ClosedMenu ] none
        , column
            [ width (px 290)
            , height fill
            , padding 12
            , spacing 16
            , Ui.background Ui.Surface
            , Element.scrollbarY
            , htmlAttribute (HtmlAttr.style "overscroll-behavior" "contain")
            , htmlAttribute (HtmlAttr.attribute "role" "dialog")
            , htmlAttribute (HtmlAttr.attribute "aria-modal" "true")
            , Region.description "Menu"
            ]
            [ row [ width fill ]
                [ el [ paddingXY 12 0 ] (Ui.heading "Menu")
                , Input.button
                    [ alignRight, padding 12, Ui.font Ui.Accent, Ui.hoverFont Ui.AccentStrong, htmlAttribute (HtmlAttr.id closeMenuId) ]
                    { onPress = Just ClosedMenu, label = text "Close" }
                ]
            , column [ width fill, Region.navigation ]
                [ item homeUrl "Home" (model.page == Home)
                , item newRoundUrl "New round" (model.page == NewRound)
                , item arrowsUrl "Arrows" isArrows
                , item bowsUrl "Bows" (isSection EquipmentPage.Bows)
                , item accessoriesUrl "Accessories" (isSection EquipmentPage.Accessories)
                , item settingsUrl "Settings" (model.page == SettingsPage)
                ]
            , column
                [ width fill
                , paddingXY 12 16
                , spacing 16
                , Border.widthEach { top = 1, bottom = 0, left = 0, right = 0 }
                , Ui.border Ui.Line
                ]
                [ themeOption model.theme
                , labelOption model.store
                ]
            ]
        ]



-- Home


homePage : Model -> Element Msg
homePage model =
    let
        ( finished, unfinished ) =
            List.partition .finished (Rounds.newestFirst model.store)

        shown =
            5
    in
    narrowPage
        -- Without serifs the first letter looks like an L.
        [ topBar (el [ width fill, paddingXY 0 12, Font.family [ Font.typeface "Georgia", Font.typeface "Noto Serif", Font.serif ] ] (title "Iocheaira"))
        , saveWarning model
        , unreadableWarning model
        , Ui.linkButton newRoundUrl "Start a new round"
        , if List.isEmpty unfinished then
            none

          else
            listCard "In progress" (List.map (roundLink model.zone) unfinished)
        , if List.isEmpty finished then
            Ui.card []
                [ Ui.heading "Finished rounds"
                , Ui.muted "Rounds you finish are kept here. If you have an export from another device, you can import it under Settings."
                ]

          else
            listCard "Finished rounds" <|
                List.map (roundLink model.zone) (List.take shown finished)
                    ++ (if List.length finished > shown then
                            [ rowLink finishedUrl (el [ centerX, Ui.font Ui.Accent ] (text ("Show all " ++ String.fromInt (List.length finished)))) ]

                        else
                            []
                       )
        , kitCard model.store
        ]


finishedPage : Model -> Element Msg
finishedPage model =
    narrowPage
        [ backLink homeUrl "Home"
        , title "Finished rounds"
        , saveWarning model
        , case List.filter .finished (Rounds.newestFirst model.store) of
            [] ->
                Ui.muted "Rounds you finish are kept here."

            finished ->
                listCard "" (List.map (roundLink model.zone) finished)
        ]


kitCard : Store -> Element Msg
kitCard store =
    let
        item url name about =
            rowLink url <|
                row [ width fill, spacing 12 ]
                    [ column [ width fill, spacing 6 ]
                        [ el [ Font.semiBold ] (text name)
                        , Ui.muted about
                        ]
                    , el [ alignRight, Ui.font Ui.Accent ] (text "›")
                    ]
    in
    listCard "Your kit"
        [ item arrowsUrl "Arrows" ("Default: " ++ ArrowType.toString (Rounds.defaultArrow store))
        , item bowsUrl "Bows" <|
            case Rounds.bowFor store store.defaultBow of
                Just bow ->
                    "Default: " ++ Bow.toString bow

                Nothing ->
                    if Dict.isEmpty store.bows then
                        "Keep track of which bow you shoot with"

                    else
                        plural (Dict.size store.bows) "bow"
        , item accessoriesUrl "Accessories" <|
            if Dict.isEmpty store.accessories then
                "Sights, stabilizers and more for your bows"

            else
                String.join ", " <|
                    plural (Dict.size store.accessories) "accessory"
                        :: (if Dict.isEmpty store.presets then
                                []

                            else
                                [ plural (Dict.size store.presets) "preset" ]
                           )
        ]


unreadableWarning : Model -> Element Msg
unreadableWarning model =
    case model.unreadable of
        Just _ ->
            Ui.notice
                [ paragraph [] [ text "The rounds saved in this browser could not be read. Download a copy now so they are not lost, then import your latest export under Settings if you have one." ]
                , Ui.button DownloadedUnreadable "Download a copy"
                ]

        Nothing ->
            none


{-| Rows with a line between them. The name can be empty.
-}
listCard : String -> List (Element Msg) -> Element Msg
listCard name rows =
    Ui.card [ padding 0, spacing 0, Element.clip ] <|
        if name == "" then
            rows

        else
            el [ padding 12 ] (Ui.heading name) :: rows


{-| A row of a card that goes to another page.
-}
rowLink : String -> Element Msg -> Element Msg
rowLink url content =
    link
        [ width fill
        , paddingXY 12 14
        , Border.widthEach { top = 1, bottom = 0, left = 0, right = 0 }
        , Ui.border Ui.Line
        , Ui.hoverBackground Ui.Page
        ]
        { url = url, label = content }


roundLink : Time.Zone -> Record -> Element Msg
roundLink zone record =
    rowLink (roundUrl record.id) <|
        row [ width fill, spacing 12 ]
            [ column [ width fill, spacing 6 ]
                [ paragraph [ Font.semiBold ] [ text (roundName record) ]
                , Ui.muted (startedAt zone record)
                , case ( record.kind, spots record ) of
                    ( Free, [ spot ] ) ->
                        Ui.muted (Target.describe spot)

                    ( Free, _ :: _ ) ->
                        Ui.muted "Several targets, sizes or distances"

                    _ ->
                        none
                , Ui.muted <|
                    case record.kind of
                        Free ->
                            plural (Dict.size record.scorecard) "end" ++ ", " ++ plural (Scorecard.arrowCount record.scorecard) "arrow"

                        Prescribed format ->
                            String.fromInt (Dict.size record.scorecard) ++ " of " ++ plural (Format.endCount format) "end"
                ]
            , column [ alignRight, spacing 6 ]
                [ el [ alignRight, Font.size 22, Font.bold, Font.variant Font.tabularNumbers ]
                    (text (String.fromInt (Scorecard.total record.scorecard)))
                , el [ alignRight, Font.size 14, Ui.font Ui.Muted ]
                    (text (String.fromInt (Scorecard.xCount record.scorecard) ++ " X"))
                ]
            ]



-- Settings


settingsPage : Model -> Element Msg
settingsPage model =
    narrowPage
        [ backLink homeUrl "Home"
        , title "Settings"
        , saveWarning model
        , Ui.card [ spacing 16 ]
            [ column [ width fill, spacing 8 ]
                [ themeOption model.theme
                , Ui.muted <|
                    if model.theme == Theme.Auto then
                        "Light or dark, like your device."

                    else
                        "This is only for this device."
                ]
            , column [ width fill, spacing 8 ]
                [ Ui.option "Units"
                    (List.map (\units -> Ui.choice (model.store.units == units) (ChoseUnits units) (Units.name units)) Units.all)
                , Ui.muted (Units.describe model.store.units)
                ]
            , labelOption model.store
            ]
        , dataCard model
        ]


themeOption : Theme -> Element Msg
themeOption theme =
    Ui.option "Appearance"
        (List.map (\other -> Ui.choice (theme == other) (ChoseTheme other) (Theme.name other)) Theme.all)


{-| Only if there are numbered arrows.
-}
labelOption : Store -> Element Msg
labelOption store =
    if Dict.isEmpty store.singles then
        none

    else
        labelSwitch store


dataCard : Model -> Element Msg
dataCard model =
    Ui.card []
        [ Ui.heading "Your data"
        , Ui.muted "Rounds are stored only in this browser. Export them to keep a backup or move them to another device. Importing adds to the rounds here and never removes any."
        , wrappedRow [ spacing 8 ]
            [ if model.store == Rounds.empty then
                none

              else
                Ui.button Exported "Export all rounds"
            , Ui.button AskedImport "Import rounds"
            ]
        , case model.imported of
            Just message ->
                Ui.notice [ paragraph [] [ text message ] ]

            Nothing ->
                none
        ]



-- Arrows


arrowsLink : Element Msg
arrowsLink =
    link [ alignRight, padding 12, Ui.font Ui.Accent, Region.description "Manage your arrows" ]
        { url = arrowsUrl, label = text "Manage" }


bowsLink : Element Msg
bowsLink =
    link [ alignRight, padding 12, Ui.font Ui.Accent, Region.description "Manage your bows" ]
        { url = bowsUrl, label = text "Manage" }


equipmentPage : Model -> EquipmentPage.Model -> Element Msg
equipmentPage model page =
    narrowPage
        ([ backLink homeUrl "Home"
         , title <|
            case page.section of
                EquipmentPage.Bows ->
                    "Your bows"

                EquipmentPage.Accessories ->
                    "Your accessories"
         , saveWarning model
         ]
            ++ EquipmentPage.view
                { changed = ChangedEquipment
                , saved = SavedBow
                , deleted = DeletedBow
                , choseDefault = ChoseDefaultBow
                , chosePreset = AttachedPreset
                , savedType = SavedType
                , deletedType = DeletedType
                , savedAccessory = SavedAccessory
                , deletedAccessory = DeletedAccessory
                , savedPreset = SavedPreset
                , deletedPreset = DeletedPreset
                }
                model.store
                page
        )


{-| If the bow in use was deleted since, or is not in the choices for another
reason, it can still be used. If it was only changed, the change has to be asked
for, since a round shows the bow as it was.
-}
bowOption : List (Maybe Bow.Shot) -> (Maybe String -> Msg) -> Maybe Bow.Shot -> Element Msg
bowOption known toMsg used =
    column [ width fill, spacing 8 ]
        [ Ui.option "Bow"
            (List.map
                (\bow ->
                    if Maybe.map .id bow == Maybe.map .id used then
                        Ui.choice True NoOp (bowName bow)

                    else
                        Ui.choice False (toMsg (Maybe.map .id bow)) (bowName bow)
                )
                known
            )
        , case used of
            Just bow ->
                if List.member used known then
                    none

                else if List.any (\other -> Maybe.map .id other == Just bow.id) known then
                    column [ width fill, spacing 8 ]
                        [ Ui.muted ("You changed " ++ bow.name ++ " since. This still uses " ++ Bow.toFullString bow ++ ".")
                        , Ui.button (toMsg (Just bow.id)) ("Use " ++ bow.name ++ " as it is now")
                        ]

                else
                    Ui.muted ("This uses " ++ Bow.toFullString bow ++ ", as it was before you changed or deleted it.")

            Nothing ->
                none
        ]


{-| To swap between the presets of the bow that the round allows.
-}
presetOption : Store -> Kind -> (Bow.Shot -> Msg) -> Maybe Bow.Shot -> Element Msg
presetOption store kind toMsg used =
    let
        presets =
            Maybe.map (Rounds.presetsFor store) used
                |> Maybe.withDefault []
                |> List.filter (.bow >> Just >> Rounds.allowsBow kind)
    in
    if List.isEmpty presets then
        none

    else
        column [ width fill, spacing 8 ]
            [ Ui.option "Accessories"
                (List.map (\{ name, bow, isOn } -> Ui.choice isOn (toMsg bow) name) presets)
            , Ui.muted <|
                case Maybe.withDefault [] (Maybe.map .accessories used) of
                    [] ->
                        "Nothing attached"

                    attached ->
                        "With " ++ String.join ", " (List.map .name attached)
            ]


bowName : Maybe Bow.Shot -> String
bowName =
    Maybe.map .name >> Maybe.withDefault "No bow"


{-| The name is not enough if the bow was changed during the round.
-}
bowNameAmong : List (Maybe Bow.Shot) -> Maybe Bow.Shot -> String
bowNameAmong others used =
    case used of
        Just bow ->
            if List.any (\other -> other /= used && Maybe.map .id other == Just bow.id) others then
                Bow.toFullString bow

            else
                bow.name

        Nothing ->
            bowName used


{-| All bows, and the choice to not use one.
-}
allBows : Store -> List (Maybe Bow.Shot)
allBows store =
    List.map (\{ id } -> Rounds.bowFor store (Just id)) (Rounds.bowChoices store) ++ [ Nothing ]


{-| To set up arrows and choose the default.
-}
arrowsPage : Model -> ArrowForms -> Element Msg
arrowsPage model forms =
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
                                { url = numberedUrl set
                                , label =
                                    text <|
                                        case List.length (Rounds.singlesOf set model.store) of
                                            0 ->
                                                "Number these arrows"

                                            count ->
                                                plural count "numbered arrow"
                                }

                        Nothing ->
                            none
                    ]
                , row [ alignRight, spacing 8 ]
                    [ if id == Nothing then
                        none

                      else
                        Ui.labelledButton ("Edit " ++ arrow.name)
                            (EditedArrow (Just { id = id, name = arrow.name, diameter = String.fromFloat arrow.diameter, length = Maybe.withDefault "" (Maybe.map (.amount >> String.fromFloat) arrow.length), lengthUnit = Maybe.withDefault (Units.length model.store.units) (Maybe.map .unit arrow.length), shaft = arrow.shaft, tip = arrow.tip, fletching = arrow.fletching }))
                            "Edit"
                    , if model.store.defaultArrow == id then
                        el [ padding 12, Font.semiBold ] (text "Default")

                      else
                        Ui.labelledButton ("Make " ++ arrow.name ++ " the default") (ChoseDefaultArrow id) "Make default"
                    ]
                ]
    in
    narrowPage
        [ backLink homeUrl "Home"
        , title "Your arrows"
        , saveWarning model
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
                column [ width fill, spacing 24 ] [ Ui.primaryButton (EditedArrow (Just { id = Nothing, name = "", diameter = "", length = "", lengthUnit = Units.length model.store.units, shaft = Nothing, tip = Nothing, fletching = Nothing })) "Add arrows", partsCard model.store ]
        ]


{-| Without them the target shows only the arrows, in their colors if they have them.
-}
labelSwitch : Store -> Element Msg
labelSwitch store =
    Ui.option "Numbers on the target"
        [ Ui.choice store.showLabels (ChoseLabels True) "Show"
        , Ui.choice (not store.showLabels) (ChoseLabels False) "Hide"
        ]


numberedPage : Model -> NumberedPage.Model -> Element Msg
numberedPage model page =
    narrowPage <|
        case Dict.get page.set model.store.arrows of
            Just custom ->
                [ backLink arrowsUrl "Your arrows"
                , title custom.arrow.name
                , saveWarning model
                ]
                    ++ NumberedPage.view
                        { changed = ChangedNumbered
                        , addedMany = AddedSingles
                        , saved = SavedSingle
                        , deleted = DeletedSingle
                        }
                        model.store
                        custom
                        page

            Nothing ->
                [ backLink arrowsUrl "Your arrows"
                , Ui.muted "These arrows were deleted."
                ]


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
                (Ui.partChoices (Rounds.partTypes model.store part) (Maybe.withDefault [] (Maybe.map List.singleton used)) change
                    ++ [ Ui.labelledButton ("Add a type of " ++ ArrowPart.partId part) (EditedPart (Just (newPart part))) "Other…" ]
                )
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
        , Ui.option "Length"
            (Input.text (width (px 100) :: Ui.decimalInputStyle)
                { onChange = \length -> EditedArrow (Just { draft | length = length })
                , text = draft.length
                , placeholder = Nothing
                , label = Input.labelHidden "Length"
                }
                :: List.map
                    (\unit -> Ui.choice (draft.lengthUnit == unit) (EditedArrow (Just { draft | lengthUnit = unit })) (ArrowLength.unitName unit))
                    ArrowLength.units
            )
        , column [ width fill, spacing 16 ] (List.map partOption ArrowPart.parts)
        , Ui.muted "Only the name and diameter are required. Some prescribed rounds also ask for the shaft, tip or fletching."
        , case ArrowType.fromTyped draft of
            Ok arrow ->
                Ui.primaryButton (SavedArrow arrow) "Save arrows"

            Err problem ->
                Ui.muted problem
        , case ( draft.id, model.confirming ) of
            ( Just id, Just DeleteArrow ) ->
                questionCard
                    ("Delete these arrows? Rounds you shot with them stay as they are."
                        ++ (if List.isEmpty (Rounds.singlesOf id model.store) then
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
                    Rounds.partTypes store part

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
            Rounds.partTypes model.store draft.part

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
                questionCard "Delete this type? Arrows and rounds that use it keep it." (DeletedPart draft.part partType) "Delete"

            ( Just _, _ ) ->
                wrappedRow [ spacing 8 ]
                    [ Ui.button (EditedPart Nothing) "Cancel"
                    , Ui.dangerButton (Asked DeletePart) "Delete type"
                    ]

            ( Nothing, _ ) ->
                Ui.button (EditedPart Nothing) "Cancel"
        ]


{-| If the arrows in use were changed or deleted since, they are not among the
choices but can still be used.
-}
arrowOption : List ArrowType -> (ArrowType -> Msg) -> ArrowType -> Element Msg
arrowOption known toMsg used =
    column [ width fill, spacing 8 ]
        [ Ui.option "Arrows"
            (List.map (\arrow -> Ui.choice (arrow == used) (toMsg arrow) (ArrowType.toString arrow)) known)
        , if List.member used known then
            none

          else
            Ui.muted ("This round uses " ++ ArrowType.toString used ++ ", as it was before you changed or deleted it.")
        ]



-- New round


newRoundPage : Model -> Element Msg
newRoundPage model =
    let
        custom =
            Dict.values model.store.formats
                |> List.sortBy (.format >> .name >> String.toLower)
    in
    narrowPage
        [ backLink homeUrl "Home"
        , title "New round"
        , Ui.card []
            [ arrowOption (Rounds.arrowChoices model.store) ChoseArrowForNext (nextArrow model)
            , arrowsLink
            ]
        , if Dict.isEmpty model.store.bows then
            none

          else
            Ui.card []
                [ bowOption (allBows model.store) ChoseBowForNext (nextBow model)
                , presetOption model.store Free AttachedPreset (nextBow model)
                , bowsLink
                ]
        , Ui.card []
            [ Ui.heading "Free shoot"
            , Ui.muted "Any number of ends, with as many arrows as you like. You can change the target, its size, the distance and the bow between ends."
            , Ui.primaryButton (StartedRound Free) "Start free shoot"
            ]
        , Ui.card [ padding 0, spacing 0, Element.clip ]
            (column [ width fill, padding 12, spacing 12 ]
                [ Ui.heading "Your prescribed rounds"
                , if List.isEmpty custom then
                    Ui.muted "Set the targets, sizes, distances, ends and arrows of a round once, then start it from here."

                  else
                    none
                , Ui.linkButton buildUrl "Create a prescribed round"
                ]
                :: List.map (\{ id, format } -> formatRow (nextArrow model) (nextBow model) (Just id) format) custom
            )
        , Ui.card [ padding 0, spacing 0, Element.clip ]
            (el [ padding 12 ] (Ui.heading "Ready-made rounds")
                :: List.map (formatRow (nextArrow model) (nextBow model) Nothing) Format.builtIn
            )
        ]


{-| The user's own have an id, and can be changed. It can only be started with
a bow and arrows it allows.
-}
formatRow : ArrowType -> Maybe Bow.Shot -> Maybe String -> Format -> Element Msg
formatRow arrow bow customId format =
    let
        problems =
            Rounds.arrowProblems (Prescribed format) arrow

        bowProblems =
            Rounds.bowProblems (Prescribed format) bow

        problem content =
            paragraph [ Font.size 14, Ui.font Ui.Danger ] [ text content ]

        allowed =
            List.isEmpty problems && List.isEmpty bowProblems
    in
    row
        [ width fill
        , padding 12
        , spacing 12
        , Border.widthEach { top = 1, bottom = 0, left = 0, right = 0 }
        , Ui.border Ui.Line
        ]
        [ column [ width fill, spacing 6 ]
            [ paragraph [ Font.semiBold ] [ text format.name ]
            , Ui.muted (Format.describe format)
            , if List.isEmpty problems then
                none

              else
                problem ("Not with " ++ ArrowType.toString arrow ++ ": " ++ String.join ", " problems ++ ". Choose other arrows above.")
            , if List.isEmpty bowProblems then
                none

              else
                case bow of
                    Just used ->
                        problem ("Not with " ++ Bow.toString used ++ ": " ++ String.join ", " bowProblems ++ ". Choose another bow above, or change this one.")

                    Nothing ->
                        problem "Choose the bow you shoot it with first. You can add yours under Bows in the menu."
            ]
        , case customId of
            Just id ->
                link [ padding 12, Ui.font Ui.Accent, Region.description ("Edit " ++ format.name) ]
                    { url = editUrl id, label = text "Edit" }

            Nothing ->
                none
        , if allowed then
            Ui.labelledButton ("Start " ++ format.name) (StartedRound (Prescribed format)) "Start"

          else
            none
        ]


buildPage : Model -> Draft -> Element Msg
buildPage model draft =
    narrowPage
        [ backLink newRoundUrl "New round"
        , title <|
            if draft.id == Nothing then
                "Create a prescribed round"

            else
                "Edit prescribed round"
        , Element.map FormMsg (FormatForm.view { categories = Rounds.typesOf BowCategory model.store, accessories = Rounds.typesOf AccessoryType model.store } (Rounds.partTypes model.store) draft.form)
        , case FormatForm.toFormat draft.form of
            Ok format ->
                Ui.primaryButton (SavedFormat format) "Save prescribed round"

            Err _ ->
                none
        , if draft.id == Nothing then
            none

          else if model.confirming == Just DeleteFormat then
            questionCard "Delete this prescribed round? Rounds you already shot with it are kept." DeletedFormat "Delete"

          else
            Ui.dangerButton (Asked DeleteFormat) "Delete prescribed round"
        ]



-- Round


{-| On a wide screen the scorecard is beside the target, otherwise below it.
-}
roundPage : Screen -> Model -> OpenRound -> Record -> Element Msg
roundPage screen model open record =
    let
        wide =
            screen.width >= 900

        panelWidth =
            400

        headerHeight =
            190

        targetSize =
            if wide then
                min (screen.width - panelWidth - 48) (screen.height - headerHeight - 12) |> max 300

            else
                min screen.width screen.height

        done =
            open.editing == Nothing && (record.finished || Rounds.isComplete record)

        header =
            column [ width fill, paddingXY 12 0, spacing 4 ]
                [ saveWarning model
                , backLink homeUrl "Home"
                , title (roundName record)
                , Ui.muted <|
                    case record.kind of
                        Free ->
                            case ( done, spots record ) of
                                ( True, [ spot ] ) ->
                                    startedAt model.zone record ++ "  ·  " ++ Target.describe spot

                                _ ->
                                    startedAt model.zone record

                        Prescribed format ->
                            startedAt model.zone record ++ "  ·  " ++ Format.describe format
                , Ui.muted <|
                    "Arrows: "
                        ++ String.join " and " (List.map ArrowType.toString (shownArrows done record))
                        ++ (case record.kind of
                                Prescribed _ ->
                                    if not (Rounds.arrowsAreOpen record) && not record.finished then
                                        " (fixed for this round)"

                                    else
                                        ""

                                Free ->
                                    ""
                           )
                , case List.filterMap identity (shownBows done record) of
                    [] ->
                        none

                    bows ->
                        column [ width fill, spacing 4 ] (List.map (\bow -> Ui.muted ("Bow: " ++ Bow.toFullString bow)) bows)
                ]

        target =
            if done then
                Target.targetElement targetSize shownSpot.face (shotArrows model.store.showLabels shownSpot record)

            else
                Target.targetElement targetSize open.rules.face (CurrentEnd.overlay model.store.showLabels open.rules open.currentEnd)
                    |> Element.map CurrentEndMsg

        -- Show one target at a time, at first the last one used.
        shownSpot =
            case open.viewing of
                Just spot ->
                    spot

                Nothing ->
                    List.reverse (spots record)
                        |> List.head
                        |> Maybe.withDefault (spotOf record.rules)

        canSetUp =
            Rounds.distanceIsOpen record.kind (shownEnd open record)
                || Rounds.sizeIsOpen record.kind (shownEnd open record)
                || (Rounds.arrowsAreOpen record && open.editing == Nothing)
                || bowIsOpen model.store open record

        aboveTarget =
            el [ width fill, paddingXY 12 0 ] <|
                if not done then
                    row [ width fill, spacing 12 ]
                        [ column [ width fill, spacing 4 ]
                            [ paragraph [ Font.size 18, Font.semiBold ] [ text (Target.describe open.rules) ]
                            , if open.rules.size == Nothing && open.setup == Nothing then
                                Ui.muted (noSize open.rules.face)

                              else
                                none
                            ]
                        , if canSetUp then
                            Ui.button ToggledSetup <|
                                if open.setup /= Nothing then
                                    "Done"

                                else
                                    "Change setup"

                          else
                            none
                        ]

                else if List.length (spots record) > 1 then
                    wrappedRow [ width fill, spacing 8 ]
                        (List.map
                            (\spot -> Ui.choice (spot == shownSpot) (Viewed spot) (Target.describe spot))
                            (spots record)
                        )

                else
                    none

        setup =
            case open.setup of
                Just typed ->
                    if done then
                        none

                    else
                        setupCard model.store open record typed

                Nothing ->
                    none

        panel =
            [ if record.finished then
                none

              else if done then
                Ui.card []
                    [ Ui.heading "All ends are shot"
                    , Ui.primaryButton FinishedRound "Finish round"
                    ]

              else
                currentEndCard model.store open record
            , scorecardCard screen open record
            , roundControls model open record
            ]
    in
    if wide then
        column [ centerX, spacing 12 ]
            [ header
            , aboveTarget
            , row [ paddingXY 12 0, spacing 24 ]
                [ el [ alignTop ] target
                , column [ width (px panelWidth), alignTop, spacing 12 ] (setup :: panel)
                ]
            ]

    else
        column [ width fill, spacing 12 ]
            [ header
            , aboveTarget
            , el [ width (fill |> maximum 560), centerX, paddingXY 12 0 ] setup
            , el [ centerX ] target
            , column [ width (fill |> maximum 560), centerX, paddingXY 12 0, spacing 12 ] panel
            ]


{-| A prescribed round is shot with one bow. In a free shoot each end can have its
own. There is nothing to choose without bows.
-}
bowIsOpen : Store -> OpenRound -> Record -> Bool
bowIsOpen store open record =
    not record.finished
        && (open.editing == Nothing || record.kind == Free)
        && not (Dict.isEmpty store.bows && open.bow == Nothing)


noSize : Face -> String
noSize face =
    "No size set. Lines are called as if it is " ++ Target.sizeToString (Target.assumedSize face) ++ "."


{-| To change what the end on the target is shot on. A prescribed round may
leave only some of it.
-}
setupCard : Store -> OpenRound -> Record -> Setup -> Element Msg
setupCard store open record typed =
    let
        rules =
            open.rules

        distanceOpen =
            Rounds.distanceIsOpen record.kind (shownEnd open record)

        sizeOpen =
            Rounds.sizeIsOpen record.kind (shownEnd open record)

        otherSizes =
            Dict.filter (\endNumber end -> end.rules.face == rules.face && Rounds.sizeIsOpen record.kind endNumber && end.rules.size /= rules.size) record.scorecard

        others =
            Dict.filter (\endNumber end -> Rounds.distanceIsOpen record.kind endNumber && end.rules.distance /= rules.distance) record.scorecard
    in
    Ui.card [ spacing 16 ]
        [ if record.kind == Free then
            Ui.option "Target"
                (List.map
                    (\face -> Ui.choice (rules.face == face) (ChoseRules (Target.changeFace face rules)) (Target.faceName face))
                    Target.faces
                )

          else
            none
        , if sizeOpen then
            SizeField.view TypedSize
                (if rules.size == Nothing then
                    noSize rules.face

                 else
                    "This decides how large your arrows are on the target, and so which lines they touch."
                )
                rules.face
                typed.size

          else
            none
        , if distanceOpen then
            DistanceField.view TypedDistance typed.distance

          else
            none
        , if record.kind == Free then
            Ui.xLineOption ChoseRules rules

          else
            none
        , if not (distanceOpen || sizeOpen) then
            none

          else if open.editing == Nothing then
            Ui.muted "This is used for the current end and the ones after it."

          else
            Ui.muted "This is used only for the end you are editing."
        , case ( open.editing, rules.size, Dict.isEmpty otherSizes ) of
            ( Nothing, Just size, False ) ->
                column [ width fill, spacing 8 ]
                    [ Ui.button (UsedSizeForAll size) ("Use " ++ Target.sizeToString size ++ " for earlier ends too")
                    , Ui.muted "The earlier ends on this target are then scored again."
                    ]

            _ ->
                none
        , case ( open.editing, rules.distance, Dict.isEmpty others ) of
            ( Nothing, Just distance, False ) ->
                Ui.button (UsedDistanceForAll distance) ("Use " ++ Distance.toString distance ++ " for earlier ends too")

            _ ->
                none
        , if Rounds.arrowsAreOpen record && open.editing == Nothing then
            column [ width fill, spacing 8 ]
                [ arrowOption (List.filter (Rounds.allowsArrow record.kind) (Rounds.arrowChoices store)) ChoseArrow record.arrow
                , Ui.muted <|
                    if Rounds.arrowsCanMix record then
                        "This is used for the next arrows. To change one that you placed, tap its score."

                    else
                        "This round has to be shot with one type of arrows, so you cannot change them after the first end."
                , if List.any ((/=) record.arrow) (Rounds.arrowsUsed record) then
                    Ui.button UsedArrowForAll ("Use " ++ record.arrow.name ++ " for the whole round")

                  else
                    none
                ]

          else
            none
        , if bowIsOpen store open record then
            column [ width fill, spacing 8 ]
                [ bowOption (List.filter (Rounds.allowsBow record.kind) (allBows store)) ChoseBow open.bow
                , presetOption store record.kind ChosePreset open.bow
                , Ui.muted <|
                    if record.kind /= Free then
                        "A prescribed round is shot with one bow, so another bow is for the whole round. Changes to the same bow are for the current end and the ones after it."

                    else if open.editing == Nothing then
                        "This is used for the current end and the ones after it."

                    else
                        "This is used only for the end you are editing."
                , if open.editing == Nothing && List.any ((/=) open.bow) (Rounds.bowsUsed record) then
                    Ui.button UsedBowForAll ("Use " ++ String.replace "No bow" "no bow" (bowName open.bow) ++ " for earlier ends too")

                  else
                    none
                ]

          else
            none
        , if open.editing == Nothing && not (List.isEmpty (numberedTypes store record)) then
            column [ width fill, spacing 12 ]
                [ Ui.option "Arrow numbers"
                    [ Ui.choice record.tracksSingles (ChoseTracking True) "Keep track"
                    , Ui.choice (not record.tracksSingles) (ChoseTracking False) "Not in this round"
                    ]
                , if record.tracksSingles then
                    labelSwitch store

                  else
                    none
                ]

          else
            none
        ]


spotOf : Rules -> Spot
spotOf { face, distance, size } =
    { face = face, distance = distance, size = size }


{-| What the saved ends were shot on, each only once.
-}
spots : Record -> List Spot
spots record =
    Dict.values record.scorecard
        |> List.map (.rules >> spotOf)
        |> List.foldl
            (\spot found ->
                if List.member spot found then
                    found

                else
                    found ++ [ spot ]
            )
            []


{-| Where the arrows of all ends on this target landed. Their numbers are only
shown if there are few enough.
-}
shotArrows : Bool -> Spot -> Record -> List (Svg msg)
shotArrows showLabels spot record =
    let
        items =
            Dict.values record.scorecard
                |> List.filter (\end -> spotOf end.rules == spot)
                |> List.concatMap .entries
                |> List.filterMap (\{ pos, arrow, single } -> Maybe.map (\place -> { arrow = Target.place spot place arrow, single = single }) pos)

        labels =
            if showLabels && List.length items <= ArrowLabels.most then
                ArrowLabels.view (Target.viewBox spot.face) { still = items, moving = [] }

            else
                []
    in
    labels ++ List.map (\{ arrow, single } -> Arrow.arrow [] { selected = False, color = Maybe.andThen .color single } arrow) items


{-| The types of arrows in the round, with the one for the next arrows unless
the round is done. By name, so that the buttons for them stay in place.
-}
shownArrows : Bool -> Record -> List ArrowType
shownArrows done record =
    let
        used =
            Rounds.arrowsUsed record
    in
    List.sortBy (.name >> String.toLower) <|
        if List.isEmpty used || not (done || List.member record.arrow used) then
            used ++ [ record.arrow ]

        else
            used


{-| The bows of the round, with the one for the next end unless the round is done.
-}
shownBows : Bool -> Record -> List (Maybe Bow.Shot)
shownBows done record =
    let
        used =
            Rounds.bowsUsed record
    in
    if done || List.member record.bow used then
        used

    else
        used ++ [ record.bow ]


{-| How many arrows there are of each type.
-}
countArrows : List ArrowType -> String
countArrows arrows =
    List.foldl
        (\arrow counts ->
            if List.any (Tuple.first >> (==) arrow) counts then
                List.map
                    (\( other, count ) ->
                        ( other
                        , if other == arrow then
                            count + 1

                          else
                            count
                        )
                    )
                    counts

            else
                counts ++ [ ( arrow, 1 ) ]
        )
        []
        arrows
        |> List.map (\( arrow, count ) -> String.fromInt count ++ " " ++ arrow.name)
        |> String.join ", "


currentEndCard : Store -> OpenRound -> Record -> Element Msg
currentEndCard store open record =
    let
        scores =
            CurrentEnd.scores open.currentEnd

        placed =
            List.length (CurrentEnd.placed open.currentEnd)

        missing =
            List.length (List.filter ((==) Nothing) scores)

        inRound =
            shownArrows False record

        -- All that could be used, with the ones in this round first.
        allArrows =
            if Rounds.arrowsCanMix record then
                inRound
                    ++ List.filter (\arrow -> Rounds.allowsArrow record.kind arrow && not (List.member arrow inRound)) (Rounds.arrowChoices store)

            else
                []

        canPick =
            List.length allArrows > 1

        pickArrow =
            case CurrentEnd.selectedArrow open.currentEnd of
                Just ( number, used ) ->
                    if canPick then
                        arrowPicker
                            (if CurrentEnd.singleChoices open.currentEnd == Nothing then
                                "Arrow " ++ String.fromInt number

                             else
                                "Type of arrow"
                            )
                            used
                            allArrows

                    else
                        none

                Nothing ->
                    if canPick && List.length inRound > 1 then
                        arrowPicker "Next arrow" open.currentEnd.next inRound

                    else
                        none

        arrowPicker label used choices =
            Ui.option label
                (List.map (\arrow -> Ui.choice (arrow == used) (PickedArrow arrow) (ArrowType.toString arrow)) choices)

        singles =
            CurrentEnd.singles open.currentEnd

        -- With the number of the arrow, lighter as long as it is assumed.
        numberedChip index ( score, single ) =
            if List.all ((==) Nothing) singles then
                chip index score

            else
                column [ spacing 2, alignTop ]
                    [ el [ centerX ] (chip index score)
                    , Ui.arrowNumber
                        [ centerX
                        , Font.size 14
                        , Font.semiBold
                        , Element.alpha <|
                            if score == Nothing then
                                0.6

                            else
                                1
                        ]
                        (Maybe.withDefault { id = "", label = "–", color = Nothing } single)
                    ]

        pickSingle =
            case CurrentEnd.singleChoices open.currentEnd of
                Just ( used, choices ) ->
                    Ui.option "Which arrow was it?"
                        (List.map (\tag -> Ui.choice (Maybe.map .id used == Just tag.id) (PickedSingle (Just tag)) tag.label) choices
                            ++ [ Ui.choice (used == Nothing) (PickedSingle Nothing) "Unknown" ]
                        )

                Nothing ->
                    none

        chip index score =
            if (canPick || not (List.isEmpty open.currentEnd.quivers)) && score /= Nothing then
                Ui.chipButton
                    { selected = Maybe.map Tuple.first (CurrentEnd.selectedArrow open.currentEnd) == Just (index + 1)
                    , description = "Arrow " ++ String.fromInt (index + 1) ++ ": " ++ Maybe.withDefault "" (Maybe.map .label score)
                    , onPress = SelectedArrow (index + 1)
                    }
                    (Ui.scoreChip 40 open.rules.face score)

            else
                Ui.scoreChip 40 open.rules.face score

        canSave =
            CurrentEnd.finished open.currentEnd /= Nothing

        hint =
            if record.kind == Free then
                "Tap the target to place an arrow"

            else if placed == 0 then
                "Tap the target to place " ++ plural missing "arrow"

            else
                "Place " ++ String.fromInt missing ++ " more"

        controls saveLabel =
            row [ width fill, spacing 8 ]
                [ if canSave then
                    Ui.primaryButton FinishedEnd saveLabel

                  else
                    el [ height (px 44), width fill ] <|
                        el [ centerY, Ui.font Ui.Muted ] (text hint)
                , if placed > 0 then
                    Ui.button RemovedArrow "Remove arrow"

                  else
                    none
                ]

        name =
            case ( open.editing, record.kind ) of
                ( Just { endNumber }, _ ) ->
                    "Editing end " ++ String.fromInt endNumber

                ( Nothing, Free ) ->
                    "End " ++ String.fromInt (Dict.size record.scorecard + 1)

                ( Nothing, Prescribed format ) ->
                    "End " ++ String.fromInt (Dict.size record.scorecard + 1) ++ " of " ++ String.fromInt (Format.endCount format)
    in
    Ui.card
        (if open.editing == Nothing then
            []

         else
            [ Ui.background Ui.Highlight ]
        )
        [ row [ width fill ]
            [ Ui.heading name
            , el [ alignRight, Font.size 22, Font.bold, Font.variant Font.tabularNumbers ] <|
                text (String.fromInt (List.sum (List.map (Maybe.map .value >> Maybe.withDefault 0) scores)))
            ]
        , wrappedRow [ width fill, spacing 6 ] (List.indexedMap numberedChip (List.map2 Tuple.pair scores singles))
        , pickSingle
        , pickArrow
        , if open.editing == Nothing then
            controls "Save end"

          else
            column [ width fill, spacing 8 ]
                [ controls "Save changes"
                , Ui.button CancelledEdit "Cancel"
                ]
        ]


scorecardCard : Screen -> OpenRound -> Record -> Element Msg
scorecardCard screen open record =
    let
        total =
            Scorecard.total record.scorecard

        arrows =
            Scorecard.arrowCount record.scorecard

        mixed =
            { spots = List.length (spots record) > 1
            , arrows = List.length (Rounds.arrowsUsed { record | currentEnd = [] }) > 1
            , bows = Rounds.bowsUsed record
            }

        canEdit =
            not record.finished && open.editing == Nothing

        rows =
            Dict.foldl
                (\endNumber end ( running, done ) ->
                    let
                        sum =
                            running + Scorecard.endTotal end
                    in
                    ( sum, endRow screen open mixed canEdit endNumber end sum :: done )
                )
                ( 0, [] )
                record.scorecard
                |> Tuple.second
                |> List.reverse
    in
    Ui.card [ padding 0, spacing 0, Element.clip ]
        [ row [ width fill, padding 12 ]
            [ Ui.heading "Scorecard"
            , el [ alignRight, Font.size 32, Font.bold, Font.variant Font.tabularNumbers ] (text (String.fromInt total))
            ]
        , if arrows == 0 then
            el [ width fill, Element.paddingEach { top = 0, right = 12, bottom = 12, left = 12 } ] <|
                Ui.muted "Saved ends appear here."

          else
            column [ width fill ]
                [ el [ width fill, Element.paddingEach { top = 0, right = 12, bottom = 12, left = 12 } ] <|
                    Ui.muted <|
                        String.join "  ·  "
                            [ case record.kind of
                                Free ->
                                    String.fromInt (Scorecard.xCount record.scorecard) ++ " X"

                                Prescribed format ->
                                    "of " ++ String.fromInt (Format.maxScore format) ++ "  ·  " ++ String.fromInt (Scorecard.xCount record.scorecard) ++ " X"
                            , plural arrows "arrow"
                            , oneDecimal (toFloat total / toFloat arrows) ++ " average"
                            ]
                , endColumns [ Font.size 13, Ui.font Ui.Muted, paddingXY 8 6 ]
                    { number = text "End"
                    , scores = text "Arrows"
                    , sum = text "Sum"
                    , running = text "Total"
                    }
                , column [ width fill ] rows
                , if canEdit then
                    el [ padding 12, width fill ] (Ui.muted "Tap an end to change it.")

                  else
                    none
                ]
        ]


{-| Keeps the columns of the scorecard aligned.
-}
endColumns : List (Element.Attribute msg) -> { number : Element msg, scores : Element msg, sum : Element msg, running : Element msg } -> Element msg
endColumns attributes { number, scores, sum, running } =
    row ([ width fill, spacing 8, Font.variant Font.tabularNumbers ] ++ attributes)
        [ el [ width (px 26) ] (el [ centerX ] number)
        , el [ width fill ] scores
        , el [ width (px 28) ] (el [ alignRight ] sum)
        , el [ width (px 36) ] (el [ alignRight ] running)
        ]


{-| Tapping an end opens it on the target, if it was saved with positions and no
other end is open. In a round with `mixed` targets, distances, arrows or bows each end tells
its own.
-}
endRow : Screen -> OpenRound -> { spots : Bool, arrows : Bool, bows : List (Maybe Bow.Shot) } -> Bool -> Int -> End -> Int -> Element Msg
endRow screen open mixed canEdit endNumber end running =
    let
        isOpen =
            Maybe.map .endNumber open.editing == Just endNumber

        chipSize =
            if screen.width < 380 then
                24

            else
                32

        content =
            endColumns [ paddingXY 8 8 ]
                { number = el [ Ui.font Ui.Muted ] (text (String.fromInt endNumber))
                , scores =
                    column [ width fill, spacing 4 ]
                        [ wrappedRow [ width fill, spacing 3 ]
                            (List.map
                                (\entry ->
                                    case entry.single of
                                        Just single ->
                                            column [ spacing 1, alignTop ]
                                                [ Ui.scoreChip chipSize end.rules.face (Just entry.score)
                                                , Ui.arrowNumber [ centerX, Font.size 12 ] single
                                                ]

                                        Nothing ->
                                            el [ alignTop ] (Ui.scoreChip chipSize end.rules.face (Just entry.score))
                                )
                                end.entries
                            )
                        , if mixed.spots then
                            Ui.muted (Target.describe end.rules)

                          else
                            none
                        , if mixed.arrows then
                            Ui.muted (countArrows (List.map .arrow end.entries))

                          else
                            none
                        , if List.length mixed.bows > 1 then
                            Ui.muted (bowNameAmong mixed.bows end.bow)

                          else
                            none
                        ]
                , sum = text (String.fromInt (Scorecard.endTotal end))
                , running = el [ Font.semiBold ] (text (String.fromInt running))
                }

        attributes =
            [ width fill
            , Border.widthEach { top = 1, bottom = 0, left = 0, right = 0 }
            , Ui.border Ui.Line
            , Ui.background <|
                if isOpen then
                    Ui.Highlight

                else
                    Ui.Surface
            ]
    in
    if canEdit && Scorecard.placed end /= Nothing then
        Input.button
            (attributes
                ++ [ Ui.hoverBackground Ui.Page
                   , Region.description <|
                        "Change end "
                            ++ String.fromInt endNumber
                            ++ ": "
                            ++ String.join ", " (List.map (.score >> .label) end.entries)
                   ]
            )
            { onPress = Just (OpenedEnd endNumber), label = content }

    else
        el attributes content


roundControls : Model -> OpenRound -> Record -> Element Msg
roundControls model open record =
    let
        loose =
            List.length record.currentEnd

        missingEnds =
            case record.kind of
                Free ->
                    0

                Prescribed format ->
                    Format.endCount format - Dict.size record.scorecard

        concerns =
            [ if missingEnds > 0 then
                "There " ++ isOrAre missingEnds ++ plural missingEnds "end" ++ " still to shoot."

              else
                ""
            , if loose > 0 then
                "There " ++ isOrAre loose ++ plural loose "arrow" ++ " on the target not in a saved end, which will not count."

              else
                ""
            ]
                |> List.filter ((/=) "")
    in
    el [ width fill, Element.paddingEach { top = 0, right = 0, bottom = 24, left = 0 } ] <|
        case ( open.editing, model.confirming ) of
            ( Just _, _ ) ->
                none

            ( Nothing, Just DeleteRound ) ->
                questionCard "Delete this round? This cannot be undone." DeletedRound "Delete round"

            ( Nothing, Just FinishRound ) ->
                questionCard
                    (String.join " " concerns ++ " Finish anyway?")
                    FinishedRound
                    "Finish round"

            ( Nothing, _ ) ->
                row [ spacing 8, width fill ]
                    [ if record.finished then
                        Ui.button ReopenedRound "Reopen round"

                      else if Dict.isEmpty record.scorecard then
                        none

                      else if Rounds.isComplete record then
                        none

                      else if not (List.isEmpty concerns) then
                        Ui.button (Asked FinishRound) "Finish round"

                      else
                        Ui.button FinishedRound "Finish round"
                    , el [ alignRight, width shrink ] (Ui.dangerButton (Asked DeleteRound) "Delete round")
                    ]



-- Words


{-| To be confirmed or cancelled.
-}
questionCard : String -> Msg -> String -> Element Msg
questionCard content msg label =
    Ui.card []
        [ paragraph [] [ text content ]
        , row [ spacing 8 ] [ Ui.dangerButton msg label, Ui.button CancelledQuestion "Cancel" ]
        ]


roundName : Record -> String
roundName record =
    case record.kind of
        Free ->
            "Free shoot"

        Prescribed format ->
            format.name


startedAt : Time.Zone -> Record -> String
startedAt zone record =
    case record.started of
        Just started ->
            describeTime zone started

        Nothing ->
            "Earlier round"


isOrAre : Int -> String
isOrAre count =
    if count == 1 then
        "is "

    else
        "are "


plural : Int -> String -> String
plural count noun =
    String.fromInt count
        ++ " "
        ++ (if count == 1 then
                noun

            else if String.endsWith "ory" noun then
                String.dropRight 1 noun ++ "ies"

            else
                noun ++ "s"
           )


oneDecimal : Float -> String
oneDecimal number =
    let
        tenths =
            round (number * 10)
    in
    String.fromInt (tenths // 10) ++ "." ++ String.fromInt (modBy 10 tenths)


describeTime : Time.Zone -> Posix -> String
describeTime zone time =
    String.fromInt (Time.toDay zone time)
        ++ " "
        ++ Tuple.second (month zone time)
        ++ " "
        ++ String.fromInt (Time.toYear zone time)
        ++ ", "
        ++ twoDigits (Time.toHour zone time)
        ++ ":"
        ++ twoDigits (Time.toMinute zone time)


{-| For file names, so that they sort by date.
-}
fileDate : Time.Zone -> Posix -> String
fileDate zone time =
    String.join "-"
        [ String.fromInt (Time.toYear zone time)
        , twoDigits (Tuple.first (month zone time))
        , twoDigits (Time.toDay zone time)
        ]


twoDigits : Int -> String
twoDigits number =
    String.padLeft 2 '0' (String.fromInt number)


month : Time.Zone -> Posix -> ( Int, String )
month zone time =
    case Time.toMonth zone time of
        Time.Jan ->
            ( 1, "Jan" )

        Time.Feb ->
            ( 2, "Feb" )

        Time.Mar ->
            ( 3, "Mar" )

        Time.Apr ->
            ( 4, "Apr" )

        Time.May ->
            ( 5, "May" )

        Time.Jun ->
            ( 6, "Jun" )

        Time.Jul ->
            ( 7, "Jul" )

        Time.Aug ->
            ( 8, "Aug" )

        Time.Sep ->
            ( 9, "Sep" )

        Time.Oct ->
            ( 10, "Oct" )

        Time.Nov ->
            ( 11, "Nov" )

        Time.Dec ->
            ( 12, "Dec" )
