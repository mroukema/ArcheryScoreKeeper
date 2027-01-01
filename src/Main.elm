module Main exposing (main)

import Arrow
import Browser
import Browser.Dom as Dom
import Browser.Events exposing (onResize)
import CurrentEnd
import Dict
import Element exposing (Element, alignRight, alignTop, centerX, centerY, column, el, fill, height, link, maximum, mouseOver, none, padding, paddingXY, paragraph, px, row, shrink, spacing, text, width, wrappedRow)
import Element.Background as Background
import Element.Border as Border
import Element.Font as Font
import Element.Input as Input
import Element.Region as Region
import Html exposing (Html)
import Ports
import Rounds exposing (Record, Rounds)
import Scorecard exposing (End)
import Target exposing (Face(..), Round)
import Task
import Time exposing (Posix)
import Ui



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
    , page : String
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
            , rounds = Dict.empty
            , page = Home
            , settings = Target.defaultRound
            , confirming = Nothing
            , imported = Nothing
            , unreadable = Nothing
            , saveFailed = False
            }

        ( model, cmd ) =
            case ( Maybe.map Rounds.decode flags.saved, flags.saved ) of
                ( Just (Ok rounds), _ ) ->
                    ( { empty | rounds = rounds }, Cmd.none )

                ( Just (Err _), Just saved ) ->
                    ( { empty | unreadable = Just saved }, Ports.keepUnreadable saved )

                _ ->
                    case Maybe.andThen (Rounds.fromLegacy now) flags.legacy of
                        Just record ->
                            saveRecord record empty

                        Nothing ->
                            ( empty, Cmd.none )

        settings =
            Rounds.newestFirst model.rounds
                |> List.head
                |> Maybe.map .round
                |> Maybe.withDefault Target.defaultRound
    in
    ( openPage flags.page { model | settings = settings }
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
    | RoundsChanged String
    | SaveFailed
    | ChoseSettings Round
    | StartedRound
    | CreatedRound Posix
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


{-| `settings` are for the next new round. `unreadable` is what was stored, if
the app could not read it.
-}
type alias Model =
    { viewport : Maybe Dom.Viewport
    , now : Posix
    , zone : Time.Zone
    , rounds : Rounds
    , page : Page
    , settings : Round
    , confirming : Maybe Question
    , imported : Maybe String
    , unreadable : Maybe String
    , saveFailed : Bool
    }


type Page
    = Home
    | NewRound
    | RoundPage OpenRound


type alias OpenRound =
    { id : String
    , currentEnd : CurrentEnd.Model
    , editing : Maybe Editing
    }


{-| While a saved end is open on the target, the end that was being shot waits
in `resume`.
-}
type alias Editing =
    { endNumber : Int
    , resume : CurrentEnd.Model
    }


type Question
    = FinishRound
    | DeleteRound


openRound : Record -> OpenRound
openRound record =
    { id = record.id
    , currentEnd = CurrentEnd.fromPositions record.round record.round.arrows record.currentEnd
    , editing = Nothing
    }


{-| The round on the page, if there is one.
-}
currentRound : Model -> Maybe ( OpenRound, Record )
currentRound model =
    case model.page of
        RoundPage open ->
            Dict.get open.id model.rounds |> Maybe.map (Tuple.pair open)

        _ ->
            Nothing



-- Pages


roundPrefix : String
roundPrefix =
    "#round/"


roundUrl : String -> String
roundUrl id =
    roundPrefix ++ id


newRoundUrl : String
newRoundUrl =
    "#new"


{-| An unknown address, or that of a deleted round, goes to the home page.
-}
openPage : String -> Model -> Model
openPage url model =
    let
        page =
            if url == newRoundUrl then
                NewRound

            else if String.startsWith roundPrefix url then
                Dict.get (String.dropLeft (String.length roundPrefix) url) model.rounds
                    |> Maybe.map (openRound >> RoundPage)
                    |> Maybe.withDefault Home

            else
                Home
    in
    { model | page = page, confirming = Nothing, imported = Nothing }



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

        PageChanged url ->
            ( openPage url model, scrollToTop )

        RoundsChanged json ->
            case Rounds.decode json of
                Ok rounds ->
                    let
                        changed =
                            { model | rounds = rounds }
                    in
                    ( case model.page of
                        RoundPage { id } ->
                            if Dict.get id rounds == Dict.get id model.rounds then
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

        ChoseSettings settings ->
            ( { model | settings = settings }, Cmd.none )

        StartedRound ->
            ( model, Task.perform CreatedRound Time.now )

        CreatedRound now ->
            -- A double tap should not start two rounds.
            if model.page == NewRound then
                let
                    record =
                        Rounds.new now model.settings

                    ( saved, cmd ) =
                        saveRecord record { model | now = now }
                in
                ( { saved | page = RoundPage (openRound record) }
                , Cmd.batch [ cmd, Ports.replacePage (roundUrl record.id) ]
                )

            else
                ( model, Cmd.none )

        CurrentEndMsg currentEndMsg ->
            withRound model <|
                \open record ->
                    let
                        ( currentEnd, cmd ) =
                            CurrentEnd.update record.round currentEndMsg open.currentEnd

                        placed =
                            CurrentEnd.positions currentEnd

                        changed =
                            { model | page = RoundPage { open | currentEnd = currentEnd } }

                        -- Changes to an open saved end are not stored until they are saved.
                        ( saved, saveCmd ) =
                            if
                                (open.editing == Nothing)
                                    && not (CurrentEnd.isDragging currentEnd)
                                    && (placed /= record.currentEnd)
                            then
                                saveRecord { record | currentEnd = placed } changed

                            else
                                ( changed, Cmd.none )
                    in
                    ( saved, Cmd.batch [ saveCmd, Cmd.map CurrentEndMsg cmd ] )

        FinishedEnd ->
            withRound model <|
                \open record ->
                    case ( CurrentEnd.finished open.currentEnd, open.editing ) of
                        ( Just shots, Just { endNumber, resume } ) ->
                            saveRecord
                                { record | scorecard = Dict.insert endNumber (Scorecard.endFromShots shots) record.scorecard }
                                { model | page = RoundPage { open | currentEnd = resume, editing = Nothing } }

                        ( Just shots, Nothing ) ->
                            let
                                added =
                                    { record
                                        | scorecard = Scorecard.addEnd (Scorecard.endFromShots shots) record.scorecard
                                        , currentEnd = []
                                    }
                            in
                            saveRecord added { model | page = RoundPage (openRound added), confirming = Nothing }

                        ( Nothing, _ ) ->
                            ( model, Cmd.none )

        OpenedEnd endNumber ->
            withRound model <|
                \open record ->
                    case ( Dict.get endNumber record.scorecard |> Maybe.andThen Scorecard.positions, open.editing ) of
                        ( Just positions, Nothing ) ->
                            ( { model
                                | confirming = Nothing
                                , page =
                                    RoundPage
                                        { open
                                            | currentEnd = CurrentEnd.fromPositions record.round (List.length positions) positions
                                            , editing = Just { endNumber = endNumber, resume = open.currentEnd }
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
                        Just { resume } ->
                            ( { model | page = RoundPage { open | currentEnd = resume, editing = Nothing } }, Cmd.none )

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
                    saveRecord reopened { model | page = RoundPage (openRound reopened), confirming = Nothing }
                        |> Tuple.mapSecond (\cmd -> Cmd.batch [ cmd, scrollToTop ])

        DeletedRound ->
            withRound model <|
                \_ record ->
                    saveRounds (Dict.remove record.id model.rounds) { model | page = Home, confirming = Nothing }
                        |> Tuple.mapSecond (\cmd -> Cmd.batch [ cmd, Ports.replacePage "#" ])

        Exported ->
            ( model
            , Ports.download
                { name = "archery-rounds-" ++ fileDate model.zone model.now ++ ".json"
                , contents = Rounds.encode model.rounds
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
                            Rounds.merge incoming model.rounds
                    in
                    saveRounds merged.rounds { model | imported = Just (describeImport merged) }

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


getViewport : Cmd Msg
getViewport =
    Task.perform ViewportResult Dom.getViewport


scrollToTop : Cmd Msg
scrollToTop =
    Task.perform (\_ -> NoOp) (Dom.setViewport 0 0)


describeImport : Rounds.Merged -> String
describeImport { added, updated, unchanged } =
    let
        parts =
            List.filterMap
                (\( count, what ) ->
                    if count > 0 then
                        Just (plural count "round" ++ " " ++ what)

                    else
                        Nothing
                )
                [ ( added, "added" ), ( updated, "updated" ), ( unchanged, "already here" ) ]
    in
    if List.isEmpty parts then
        "There are no rounds in that file."

    else
        "Import done: " ++ String.join ", " parts ++ "."



-- Saving


saveRecord : Record -> Model -> ( Model, Cmd Msg )
saveRecord record model =
    saveRounds (Dict.insert record.id { record | updated = model.now } model.rounds) model


saveRounds : Rounds -> Model -> ( Model, Cmd Msg )
saveRounds rounds model =
    ( { model | rounds = rounds, saveFailed = False }, Ports.saveRounds (Rounds.encode rounds) )



-- Subscriptions


subscriptions : Model -> Sub Msg
subscriptions model =
    Sub.batch
        [ onResize WindowResize
        , Time.every 10000 Ticked
        , Ports.pageChanged PageChanged
        , Ports.roundsChanged RoundsChanged
        , Ports.saveFailed (\_ -> SaveFailed)
        , Ports.pickedFile PickedFile
        , case model.page of
            RoundPage { currentEnd } ->
                Sub.map CurrentEndMsg (CurrentEnd.subscriptions currentEnd)

            _ ->
                Sub.none
        ]



-- View


view : Model -> Html Msg
view model =
    Element.layout
        [ Background.color Ui.colors.page
        , Font.color Ui.colors.ink
        , Font.size 16
        , Font.family [ Font.typeface "system-ui", Font.typeface "-apple-system", Font.typeface "Segoe UI", Font.typeface "Roboto", Font.sansSerif ]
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
                case ( model.page, currentRound model ) of
                    ( _, Just ( open, record ) ) ->
                        roundPage screen model open record

                    ( NewRound, _ ) ->
                        newRoundPage model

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
            [ paragraph [] [ text "This browser could not save your last change. Export your rounds from the home screen before closing the app." ] ]

    else
        none


backLink : Element Msg
backLink =
    link [ paddingXY 0 12, Font.color Ui.colors.accent, mouseOver [ Font.color Ui.colors.accentDark ] ]
        { url = "#", label = text "‹ Home" }


title : String -> Element msg
title content =
    paragraph [ Region.heading 1, Font.size 24, Font.bold ] [ text content ]



-- Home


homePage : Model -> Element Msg
homePage model =
    let
        ( finished, unfinished ) =
            List.partition .finished (Rounds.newestFirst model.rounds)
    in
    narrowPage
        [ el [ paddingXY 0 12 ] (title "Archery Score Keeper")
        , saveWarning model
        , unreadableWarning model
        , Ui.linkButton newRoundUrl "Start a new round"
        , if List.isEmpty unfinished then
            none

          else
            roundList model "In progress" unfinished
        , if List.isEmpty finished then
            Ui.card []
                [ Ui.heading "Finished rounds"
                , Ui.muted "Rounds you finish are kept here."
                ]

          else
            roundList model "Finished rounds" finished
        , dataCard model
        ]


unreadableWarning : Model -> Element Msg
unreadableWarning model =
    case model.unreadable of
        Just _ ->
            Ui.notice
                [ paragraph [] [ text "The rounds saved in this browser could not be read. Download a copy now so they are not lost, then import your latest export if you have one." ]
                , Ui.button DownloadedUnreadable "Download a copy"
                ]

        Nothing ->
            none


dataCard : Model -> Element Msg
dataCard model =
    Ui.card []
        [ Ui.heading "Your data"
        , Ui.muted "Rounds are stored only in this browser. Export them to keep a backup or move them to another device. Importing adds to the rounds here and never removes any."
        , wrappedRow [ spacing 8 ]
            [ if Dict.isEmpty model.rounds then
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


roundList : Model -> String -> List Record -> Element Msg
roundList model name records =
    Ui.card [ padding 0, spacing 0, Element.clip ]
        (el [ padding 12 ] (Ui.heading name)
            :: List.map (roundLink model.zone) records
        )


roundLink : Time.Zone -> Record -> Element Msg
roundLink zone record =
    link
        [ width fill
        , paddingXY 12 14
        , Border.widthEach { top = 1, bottom = 0, left = 0, right = 0 }
        , Border.color Ui.colors.line
        , mouseOver [ Background.color Ui.colors.page ]
        ]
        { url = roundUrl record.id
        , label =
            row [ width fill, spacing 12 ]
                [ column [ width fill, spacing 6 ]
                    [ paragraph [ Font.semiBold ] [ text (roundName zone record) ]
                    , Ui.muted
                        (faceName record.round.face
                            ++ ", "
                            ++ plural (Dict.size record.scorecard) "end"
                            ++ " of "
                            ++ String.fromInt record.round.arrows
                            ++ " arrows"
                        )
                    ]
                , column [ alignRight, spacing 6 ]
                    [ el [ alignRight, Font.size 22, Font.bold, Font.variant Font.tabularNumbers ]
                        (text (String.fromInt (Scorecard.total record.scorecard)))
                    , el [ alignRight, Font.size 14, Font.color Ui.colors.muted ]
                        (text (String.fromInt (Scorecard.xCount record.scorecard) ++ " X"))
                    ]
                ]
        }



-- New round


newRoundPage : Model -> Element Msg
newRoundPage { settings } =
    let
        option name choices =
            column [ width fill, spacing 8 ]
                [ el [ Font.semiBold ] (text name)
                , wrappedRow [ spacing 8 ] choices
                ]
    in
    narrowPage
        [ backLink
        , title "New round"
        , Ui.card [ spacing 20 ]
            [ option "Target"
                [ Ui.choice (settings.face == TenRing) (ChoseSettings { settings | face = TenRing }) (faceName TenRing)
                , Ui.choice (settings.face == Field) (ChoseSettings { settings | face = Field }) (faceName Field)
                ]
            , option "Arrows per end"
                (List.map
                    (\arrows -> Ui.choice (settings.arrows == arrows) (ChoseSettings { settings | arrows = arrows }) (String.fromInt arrows))
                    Target.arrowChoices
                )
            , option "An arrow touching the X line"
                [ Ui.choice (not settings.innerX) (ChoseSettings { settings | innerX = False }) "Scores up"
                , Ui.choice settings.innerX (ChoseSettings { settings | innerX = True }) "Scores down"
                ]
            ]
        , Ui.primaryButton StartedRound "Start round"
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
            100

        targetSize =
            if wide then
                min (screen.width - panelWidth - 48) (screen.height - headerHeight - 12) |> max 300

            else
                min screen.width screen.height

        header =
            column [ width fill, paddingXY 12 0, spacing 4 ]
                [ saveWarning model
                , backLink
                , title (roundName model.zone record)
                , Ui.muted (describeRound record.round)
                ]

        target =
            if record.finished then
                Target.targetElement targetSize record.round.face (shotArrows record)

            else
                Target.targetElement targetSize record.round.face (CurrentEnd.overlay record.round open.currentEnd)
                    |> Element.map CurrentEndMsg

        panel =
            [ if record.finished then
                none

              else
                currentEndCard open record
            , scorecardCard screen open record
            , roundControls model open record
            ]
    in
    if wide then
        column [ centerX, spacing 12 ]
            [ header
            , row [ paddingXY 12 0, spacing 24 ]
                [ el [ alignTop ] target
                , column [ width (px panelWidth), alignTop, spacing 12 ] panel
                ]
            ]

    else
        column [ width fill, spacing 12 ]
            [ header
            , el [ centerX ] target
            , column [ width (fill |> maximum 560), centerX, paddingXY 12 0, spacing 12 ] panel
            ]


{-| Where the arrows of all ends landed.
-}
shotArrows record =
    List.concat (Dict.values record.scorecard)
        |> List.filterMap .pos
        |> List.map (Arrow.defaultArrow >> Arrow.arrow [] False)


currentEndCard : OpenRound -> Record -> Element Msg
currentEndCard open record =
    let
        scores =
            CurrentEnd.scores open.currentEnd

        missing =
            List.length (List.filter ((==) Nothing) scores)

        hint =
            el [ height (px 44), width fill ] <|
                el [ centerY, Font.color Ui.colors.muted ] <|
                    text ("Tap the target to place " ++ plural missing "arrow")

        ( name, controls ) =
            case open.editing of
                Just { endNumber } ->
                    ( "Editing end " ++ String.fromInt endNumber
                    , row [ width fill, spacing 8 ]
                        [ Ui.primaryButton FinishedEnd "Save changes"
                        , Ui.button CancelledEdit "Cancel"
                        ]
                    )

                Nothing ->
                    ( "End " ++ String.fromInt (Dict.size record.scorecard + 1)
                    , if missing == 0 then
                        Ui.primaryButton FinishedEnd "Save end"

                      else
                        hint
                    )
    in
    Ui.card
        (if open.editing == Nothing then
            []

         else
            [ Background.color Ui.colors.highlight ]
        )
        [ row [ width fill ]
            [ Ui.heading name
            , el [ alignRight, Font.size 22, Font.bold, Font.variant Font.tabularNumbers ] <|
                text (String.fromInt (List.sum (List.map (Maybe.map .value >> Maybe.withDefault 0) scores)))
            ]
        , row [ spacing 6 ] (List.map (Ui.scoreChip 40 record.round.face) scores)
        , controls
        ]


scorecardCard : Screen -> OpenRound -> Record -> Element Msg
scorecardCard screen open record =
    let
        total =
            Scorecard.total record.scorecard

        arrows =
            Scorecard.arrowCount record.scorecard

        canEdit =
            not record.finished && open.editing == Nothing

        rows =
            Dict.foldl
                (\endNumber end ( running, done ) ->
                    let
                        sum =
                            running + Scorecard.endTotal end
                    in
                    ( sum, endRow screen open record canEdit endNumber end sum :: done )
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
                            [ String.fromInt (Scorecard.xCount record.scorecard) ++ " X"
                            , plural arrows "arrow"
                            , oneDecimal (toFloat total / toFloat arrows) ++ " average"
                            ]
                , endColumns [ Font.size 13, Font.color Ui.colors.muted, paddingXY 8 6 ]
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
other end is open.
-}
endRow : Screen -> OpenRound -> Record -> Bool -> Int -> End -> Int -> Element Msg
endRow screen open record canEdit endNumber end running =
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
                { number = el [ Font.color Ui.colors.muted ] (text (String.fromInt endNumber))
                , scores = row [ spacing 3 ] (List.map (.score >> Just >> Ui.scoreChip chipSize record.round.face) end)
                , sum = text (String.fromInt (Scorecard.endTotal end))
                , running = el [ Font.semiBold ] (text (String.fromInt running))
                }

        attributes =
            [ width fill
            , Border.widthEach { top = 1, bottom = 0, left = 0, right = 0 }
            , Border.color Ui.colors.line
            , Background.color <|
                if isOpen then
                    Ui.colors.highlight

                else
                    Ui.colors.surface
            ]
    in
    if canEdit && Scorecard.positions end /= Nothing then
        Input.button
            (attributes
                ++ [ mouseOver [ Background.color Ui.colors.page ]
                   , Region.description <|
                        "Change end "
                            ++ String.fromInt endNumber
                            ++ ": "
                            ++ String.join ", " (List.map (.score >> .label) end)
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

        question content msg label =
            Ui.card []
                [ paragraph [] [ text content ]
                , row [ spacing 8 ] [ Ui.dangerButton msg label, Ui.button CancelledQuestion "Cancel" ]
                ]
    in
    el [ width fill, Element.paddingEach { top = 0, right = 0, bottom = 24, left = 0 } ] <|
        case ( open.editing, model.confirming ) of
            ( Just _, _ ) ->
                none

            ( Nothing, Just DeleteRound ) ->
                question "Delete this round? This cannot be undone." DeletedRound "Delete round"

            ( Nothing, Just FinishRound ) ->
                question
                    (plural loose "arrow" ++ " on the target not in a saved end will not count. Finish anyway?")
                    FinishedRound
                    "Finish round"

            ( Nothing, Nothing ) ->
                row [ spacing 8, width fill ]
                    [ if record.finished then
                        Ui.button ReopenedRound "Reopen round"

                      else if Dict.isEmpty record.scorecard then
                        none

                      else if loose > 0 then
                        Ui.button (Asked FinishRound) "Finish round"

                      else
                        Ui.button FinishedRound "Finish round"
                    , el [ alignRight, width shrink ] (Ui.dangerButton (Asked DeleteRound) "Delete round")
                    ]



-- Words


faceName : Face -> String
faceName face =
    case face of
        TenRing ->
            "Ten ring"

        Field ->
            "Field"


describeRound : Round -> String
describeRound round =
    faceName round.face
        ++ " target, "
        ++ String.fromInt round.arrows
        ++ " arrows per end, X line scores "
        ++ (if round.innerX then
                "down"

            else
                "up"
           )


roundName : Time.Zone -> Record -> String
roundName zone record =
    case record.started of
        Just started ->
            describeTime zone started

        Nothing ->
            "Earlier round"


plural : Int -> String -> String
plural count noun =
    String.fromInt count
        ++ " "
        ++ noun
        ++ (if count == 1 then
                ""

            else
                "s"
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
