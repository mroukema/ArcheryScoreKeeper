module Update exposing (getViewport, saveRecord, update)

{-| What happens to the state of the app, and saving it.
-}

import Arrow.Part as ArrowPart
import Browser.Dom as Dom
import Dict exposing (Dict)
import Model exposing (ArrowDraft, Model, Msg(..), NoteSubject(..), OpenRound, Page(..))
import Page.Equipment as EquipmentPage
import Page.FormatForm as FormatForm
import Ports
import Round exposing (Kind(..), Record)
import Round.CurrentEnd as CurrentEnd
import Round.Note as Note
import Round.Scorecard as Scorecard
import Route
import Store exposing (CustomAccessory, CustomArrow, CustomBow, CustomFormat, CustomPreset, CustomSingle, Store, TypeOf(..))
import Store.Codec as Codec
import Store.Merge as Merge
import Task
import Time
import Ui.DistanceField as DistanceField
import Ui.SizeField as SizeField
import Ui.Theme as Theme
import Units
import Words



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
                ( { model | menu = True }, Cmd.batch [ Ports.openMenu (), focusOn Model.closeMenuId ] )

        ClosedMenu ->
            if model.menu then
                ( { model | menu = False }, Cmd.batch [ Ports.closeMenu (), focusOn Model.menuButtonId ] )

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
                focusOn Model.closeMenuId

              else
                focusOn Model.menuButtonId
            )

        PageChanged url ->
            ( Model.openPage url model, scrollToTop )

        RoundsChanged json ->
            case Codec.decode json of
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
                                Model.openPage (Route.roundUrl id) changed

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
            if model.page == NewRound && Round.allowsArrow kind (Model.nextArrow model) && Round.allowsBow kind (Model.nextBow model) then
                let
                    record =
                        Round.new now (Store.lastFreeRules model.store) (Model.nextArrow model) (Model.nextBow model) kind

                    ( saved, cmd ) =
                        saveRecord record { model | now = now }
                in
                ( { saved | page = RoundPage (Model.openRound model.store record) }
                , Cmd.batch [ cmd, Ports.replacePage (Route.roundUrl record.id) ]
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
                    if Round.distanceIsOpen record.kind (Model.shownEnd open record) then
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
                    if Round.sizeIsOpen record.kind (Model.shownEnd open record) then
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
                    saveRecord { record | scorecard = Dict.map (Round.setSize record.kind open.rules.face size) record.scorecard } model

        UsedDistanceForAll distance ->
            withRound model <|
                \_ record ->
                    saveRecord { record | scorecard = Dict.map (Round.setDistance record.kind distance) record.scorecard } model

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
                    if not (Round.arrowsAreOpen record && Round.allowsArrow record.kind arrow) || open.editing /= Nothing then
                        ( model, Cmd.none )

                    else if Round.arrowsCanMix record then
                        saveCurrentEnd { open | currentEnd = { currentEnd | next = arrow } } record model

                    else
                        saveCurrentEnd { open | currentEnd = CurrentEnd.useForAll open.rules arrow currentEnd } record model

        PickedArrow arrow ->
            withRound model <|
                \open record ->
                    if Round.arrowsCanMix record && not record.finished then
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
                        { model | page = RoundPage { open | currentEnd = CurrentEnd.withQuivers (Model.quivers model.store changed) open.currentEnd } }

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
                    if List.isEmpty (Store.singlesOf set model.store) then
                        saveStore (Store.addSingles now set count model.store) model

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
                        saveStore (Store.saveSingle (CustomSingle id now page.set single) model.store)
                            { model | page = NumberedPage { page | draft = Nothing } }

                _ ->
                    ( model, Cmd.none )

        DeletedSingle id ->
            case model.page of
                NumberedPage page ->
                    saveStore (Store.removeSingle id model.store)
                        { model | page = NumberedPage { page | draft = Nothing, deleting = False } }

                _ ->
                    ( model, Cmd.none )

        UsedArrowForAll ->
            withRound model <|
                \open record ->
                    let
                        tags =
                            if record.tracksSingles then
                                Store.singlesFor model.store open.currentEnd.next

                            else
                                []
                    in
                    if Round.arrowsCanMix record && not record.finished && open.editing == Nothing then
                        saveRecord (Round.useForAll tags open.currentEnd.next record)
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
                        { model | page = ArrowsPage Model.noArrowForms, confirming = Nothing }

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
                { model | page = ArrowsPage Model.noArrowForms, confirming = Nothing }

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
                            saveStore (Store.savePart now part replaced partType model.store)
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
            saveStore (Store.removePart part partType model.store)
                { model | page = ArrowsPage Model.noArrowForms, confirming = Nothing }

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
                        saveStore (Store.saveBow (CustomBow id now bow) model.store) (closeForms model)

                _ ->
                    ( model, Cmd.none )

        DeletedBow id ->
            saveStore (Store.removeBow id model.store) (closeForms model)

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
            saveStore (Store.saveType now what replaced partType model.store)
                (changeEquipment (choose >> (\page -> { page | typeDraft = Nothing, deleting = False })) model)

        DeletedType what partType ->
            saveStore (Store.removeType what partType model.store) (closeForms model)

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
                        saveStore (Store.saveAccessory (CustomAccessory id now accessory) model.store)
                            { model | page = EquipmentPage { attached | accessory = Nothing, deleting = False } }

                _ ->
                    ( model, Cmd.none )

        DeletedAccessory id ->
            saveStore (Store.removeAccessory id model.store) (closeForms model)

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
                        saveStore (Store.savePreset (CustomPreset id now preset) bows model.store)
                            { model | page = EquipmentPage { page | draft = Maybe.map use page.draft, preset = Nothing, deleting = False } }

                _ ->
                    ( model, Cmd.none )

        DeletedPreset id ->
            let
                remove draft =
                    { draft | presets = List.filter ((/=) id) draft.presets }
            in
            saveStore (Store.removePreset id model.store)
                (changeEquipment (\page -> { page | draft = Maybe.map remove page.draft, preset = Nothing, deleting = False }) model)

        ChoseBowForNext id ->
            ( { model | bow = Just id }, Cmd.none )

        ChoseBow id ->
            withRound model <|
                \open record ->
                    let
                        bow =
                            Store.bowFor model.store id
                    in
                    if record.finished || not (Round.allowsBow record.kind bow) then
                        ( model, Cmd.none )

                    else if record.kind == Free || (open.editing == Nothing && Maybe.map .id bow == Maybe.map .id record.bow) then
                        -- The same bow can have other accessories from now on.
                        saveCurrentEnd { open | bow = bow } record model

                    else if open.editing == Nothing then
                        saveRecord (Round.useBowForAll bow record) { model | page = RoundPage { open | bow = bow } }

                    else
                        ( model, Cmd.none )

        AttachedPreset bow ->
            saveStore (Store.attach model.now bow model.store) model

        ChosePreset bow ->
            withRound model <|
                \open record ->
                    if record.finished || not (Round.allowsBow record.kind (Just bow)) then
                        ( model, Cmd.none )

                    else if open.editing /= Nothing then
                        -- Only what was on the bow for that end.
                        ( { model | page = RoundPage { open | bow = Just bow } }, Cmd.none )

                    else
                        saveRecord { record | bow = Just bow }
                            { model | page = RoundPage { open | bow = Just bow }, store = Store.attach model.now bow model.store }

        UsedBowForAll ->
            withRound model <|
                \open record ->
                    saveRecord (Round.useBowForAll open.bow record) model

        RemovedArrow ->
            withRound model <|
                \open record ->
                    let
                        note =
                            case CurrentEnd.toRemove open.currentEnd of
                                Just number ->
                                    Note.removedShot number (List.length (CurrentEnd.placed open.currentEnd)) open.note

                                Nothing ->
                                    open.note
                    in
                    saveCurrentEnd { open | currentEnd = CurrentEnd.removeArrow open.rules open.currentEnd, note = note } record model

        ToggledDetails ->
            withRound model <|
                \open _ ->
                    ( { model | page = RoundPage { open | showDetails = not open.showDetails, naming = Nothing } }, Cmd.none )

        TypedName name ->
            withRound model <|
                \open _ ->
                    ( { model | page = RoundPage { open | naming = name } }, Cmd.none )

        SavedName ->
            withRound model <|
                \open record ->
                    let
                        typed =
                            String.trim (Maybe.withDefault record.name open.naming)

                        name =
                            if typed == Words.originalName record then
                                ""

                            else
                                typed
                    in
                    if String.length name > Round.longestName then
                        ( model, Cmd.none )

                    else
                        saveRecord { record | name = name } { model | page = RoundPage { open | naming = Nothing } }

        OpenedNote ->
            withRound model <|
                \open _ ->
                    ( { model | page = RoundPage { open | showNote = True } }, Ports.continueTyping Model.endNoteId )

        TypedNote note ->
            withRound model <|
                \open record ->
                    saveCurrentEnd { open | note = note, showNote = True } record model

        ChangedNoteForm form ->
            withRound model <|
                \open _ ->
                    ( { model | page = RoundPage { open | noteForm = form } }, Cmd.none )

        SavedNote ->
            withRound model <|
                \open record ->
                    case open.noteForm of
                        Just form ->
                            let
                                note =
                                    String.trim form.note

                                changed =
                                    case form.subject of
                                        WholeRound ->
                                            { record | roundNote = note }

                                        SavedEnd endNumber ->
                                            { record | scorecard = Dict.update endNumber (Maybe.map (\end -> { end | note = note })) record.scorecard }

                                        EndToChoose ->
                                            record
                            in
                            saveRecord changed { model | page = RoundPage { open | noteForm = Nothing } }

                        Nothing ->
                            ( model, Cmd.none )

        AndContinued id inner ->
            update inner model
                |> Tuple.mapSecond (\cmd -> Cmd.batch [ cmd, Ports.continueTyping id ])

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
                        ( Just shots, Just { endNumber, resume, resumeRules, resumeBow, resumeNote } ) ->
                            saveRecord
                                { record | scorecard = Dict.insert endNumber (Scorecard.endFromShots open.rules open.bow open.note shots) record.scorecard }
                                { model | page = RoundPage { open | rules = resumeRules, bow = resumeBow, note = resumeNote, showNote = False, currentEnd = resume, editing = Nothing, setup = Nothing } }

                        ( Just shots, Nothing ) ->
                            let
                                added =
                                    { record
                                        | scorecard = Scorecard.addEnd (Scorecard.endFromShots open.rules open.bow open.note shots) record.scorecard
                                        , rules = Round.nextRules record.kind (Round.nextEnd record + 1) open.rules
                                        , currentEnd = []
                                        , note = ""
                                    }
                            in
                            saveRecord added { model | page = RoundPage (Model.refreshRound model.store added open), confirming = Nothing }

                        ( Nothing, _ ) ->
                            ( model, Cmd.none )

        OpenedEnd endNumber ->
            withRound model <|
                \open record ->
                    case ( Round.savedEnd endNumber record, open.editing ) of
                        ( Just ( { rules, bow, note }, placed ), Nothing ) ->
                            ( { model
                                | confirming = Nothing
                                , page =
                                    RoundPage
                                        { open
                                            | rules = rules
                                            , bow = bow
                                            , note = note
                                            , showNote = False
                                            , currentEnd = CurrentEnd.fromPlaced rules (Model.quivers model.store record) record.arrow (Round.arrowLimit record.kind endNumber) placed
                                            , editing = Just { endNumber = endNumber, resume = open.currentEnd, resumeRules = open.rules, resumeBow = open.bow, resumeNote = open.note }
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
                        Just { resume, resumeRules, resumeBow, resumeNote } ->
                            ( { model | page = RoundPage { open | rules = resumeRules, bow = resumeBow, note = resumeNote, showNote = False, currentEnd = resume, editing = Nothing, setup = Nothing } }, Cmd.none )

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
                \open record ->
                    let
                        reopened =
                            { record | finished = False }
                    in
                    saveRecord reopened { model | page = RoundPage (Model.refreshRound model.store reopened open), confirming = Nothing }
                        |> Tuple.mapSecond (\cmd -> Cmd.batch [ cmd, scrollToTop ])

        DeletedRound ->
            withRound model <|
                \_ record ->
                    saveRounds (Dict.remove record.id model.store.rounds) { model | page = Home, confirming = Nothing }
                        |> Tuple.mapSecond (\cmd -> Cmd.batch [ cmd, Ports.replacePage "#" ])

        Exported ->
            ( model
            , Ports.download
                { name = "archery-rounds-" ++ Words.fileDate model.zone model.now ++ ".json"
                , contents = Codec.encode model.store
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
            case Codec.decode contents of
                Ok incoming ->
                    let
                        merged =
                            Merge.merge incoming model.store
                    in
                    saveStore merged.store { model | imported = Just (describeImport merged) }

                Err Codec.NewerVersion ->
                    ( { model | imported = Just "That file was made by a newer version of this app. Close and reopen the app to update it, then import again." }, Cmd.none )

                Err Codec.Unreadable ->
                    ( { model | imported = Just "That file could not be read, so nothing was imported. Choose a file made with Export." }, Cmd.none )

        NoOp ->
            ( model, Cmd.none )


{-| Do something with the round on the page. Messages that arrive after leaving
it are ignored.
-}
withRound : Model -> (OpenRound -> Record -> ( Model, Cmd Msg )) -> ( Model, Cmd Msg )
withRound model change =
    case Model.currentRound model of
        Just ( open, record ) ->
            change open record

        Nothing ->
            ( model, Cmd.none )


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


focusOn : String -> Cmd Msg
focusOn id =
    Task.attempt (\_ -> NoOp) (Dom.focus id)


getViewport : Cmd Msg
getViewport =
    Task.perform ViewportResult Dom.getViewport


scrollToTop : Cmd Msg
scrollToTop =
    Task.perform (\_ -> NoOp) (Dom.setViewport 0 0)


describeImport : Merge.Merged -> String
describeImport merged =
    let
        describe noun { added, updated, unchanged } =
            List.filterMap
                (\( count, what ) ->
                    if count > 0 then
                        Just (Words.plural count noun ++ " " ++ what)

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
            { record | rules = open.rules, bow = open.bow, note = open.note, currentEnd = CurrentEnd.placed open.currentEnd, arrow = open.currentEnd.next }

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
        |> Tuple.mapSecond (\cmd -> Cmd.batch [ cmd, Ports.replacePage Route.newRoundUrl ])


saveStore : Store -> Model -> ( Model, Cmd Msg )
saveStore store model =
    ( { model | store = store, saveFailed = False }, Ports.saveRounds (Codec.encode store) )
