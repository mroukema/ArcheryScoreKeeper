module Page.Round exposing (view)

{-| A round on its target, with its scorecard.
-}

import Arrow.Drawing as Arrow
import Arrow.Labels as ArrowLabels
import Arrow.Type as ArrowType
import Bow
import Dict
import Element exposing (Element, alignRight, alignTop, centerX, centerY, column, el, fill, height, maximum, none, paddingXY, paragraph, px, row, shrink, spacing, text, width, wrappedRow)
import Element.Font as Font
import Element.Input as Input
import Model exposing (Model, Msg(..), OpenRound, Question(..))
import Page.Layout as Layout exposing (Screen)
import Page.Round.Notes as Notes
import Page.Round.Scorecard as ScorecardCard
import Page.Round.Setup as Setup
import Round exposing (Kind(..), Record, Spot)
import Round.CurrentEnd as CurrentEnd
import Round.Format as Format
import Route
import Store exposing (Store)
import Svg exposing (Svg)
import Target
import Ui
import Words


{-| On a wide screen the scorecard is beside the target, otherwise below it.
-}
view : Screen -> Model -> OpenRound -> Record -> Element Msg
view screen model open record =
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
            open.editing == Nothing && (record.finished || Round.isComplete record)

        header =
            column [ width fill, paddingXY 12 0, spacing 4 ]
                [ Layout.saveWarning model
                , Layout.backLink Route.homeUrl "Home"
                , Layout.title (Words.roundName record)
                , row [ width fill, spacing 12 ]
                    [ Ui.muted (Words.startedAt model.zone record)
                    , Ui.expander open.showDetails ToggledDetails "Details"
                    ]
                , if open.showDetails then
                    details done open record

                  else
                    none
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
                    List.reverse (Round.spots record)
                        |> List.head
                        |> Maybe.withDefault (Round.spotOf record.rules)

        canSetUp =
            Round.distanceIsOpen record.kind (Model.shownEnd open record)
                || Round.sizeIsOpen record.kind (Model.shownEnd open record)
                || (Round.arrowsAreOpen record && open.editing == Nothing)
                || Setup.bowIsOpen model.store open record

        aboveTarget =
            el [ width fill, paddingXY 12 0 ] <|
                if not done then
                    row [ width fill, spacing 12 ]
                        [ column [ width fill, spacing 4 ]
                            [ paragraph [ Font.size 18, Font.semiBold ] [ text (Target.describe open.rules) ]
                            , if open.rules.size == Nothing && open.setup == Nothing then
                                Ui.muted (Setup.noSize open.rules.face)

                              else
                                none
                            , if open.rules.linesDown && open.setup == Nothing then
                                Ui.muted
                                    (if Target.hasX open.rules.face && not open.rules.innerX then
                                        "An arrow touching a line scores down, but up at the X."

                                     else
                                        "An arrow touching a line scores down."
                                    )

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

                else if List.length (Round.spots record) > 1 then
                    wrappedRow [ width fill, spacing 8 ]
                        (List.map
                            (\spot -> Ui.choice (spot == shownSpot) (Viewed spot) (Target.describe spot))
                            (Round.spots record)
                        )

                else
                    none

        setup =
            case open.setup of
                Just typed ->
                    if done then
                        none

                    else
                        Setup.view model.store open record typed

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
            , ScorecardCard.view screen open record
            , Notes.view done open record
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


{-| What the round is shot with, and its name.
-}
details : Bool -> OpenRound -> Record -> Element Msg
details done open record =
    column [ width fill, spacing 4, Element.paddingEach { top = 0, right = 0, bottom = 8, left = 0 } ]
        [ case ( record.kind, done, Round.spots record ) of
            ( Free, True, [ spot ] ) ->
                Ui.muted (Target.describe spot)

            ( Free, _, _ ) ->
                none

            ( Prescribed format, _, _ ) ->
                Ui.muted (Format.describe format)
        , case ( record.kind, Target.describeLines (List.map .rules (Dict.values record.scorecard)) ) of
            ( Free, Just lines ) ->
                Ui.muted ("Saved ends: " ++ lines)

            _ ->
                none
        , Ui.muted <|
            "Arrows: "
                ++ String.join " and " (List.map ArrowType.toString (Round.shownArrows done record))
                ++ (if record.kind /= Free && not (Round.arrowsAreOpen record) && not record.finished then
                        " (fixed for this round)"

                    else
                        ""
                   )
        , column [ width fill, spacing 4 ]
            (List.filterMap identity (Round.shownBows done record)
                |> List.map (\bow -> Ui.muted ("Bow: " ++ Bow.toFullString bow))
            )
        , el [ width fill, Element.paddingEach { top = 8, right = 0, bottom = 0, left = 0 } ] <|
            case open.naming of
                Just typed ->
                    nameForm record typed

                Nothing ->
                    Ui.button (TypedName (Just record.name)) "Rename round"
        ]


nameForm : Record -> String -> Element Msg
nameForm record typed =
    Ui.card [ width (fill |> maximum 560) ]
        [ Input.text Ui.inputStyle
            { onChange = Just >> TypedName
            , text = typed
            , placeholder = Nothing
            , label = Input.labelAbove [ Font.semiBold ] (text "Name of this round")
            }
        , Ui.muted ("It was started as " ++ Words.originalName record ++ ", which stays below the name. Leave this empty to use only that.")
        , row [ width fill, spacing 8 ]
            [ if String.length (String.trim typed) > Round.longestName then
                Ui.muted ("The name can have up to " ++ String.fromInt Round.longestName ++ " characters.")

              else
                Ui.primaryButton SavedName "Save name"
            , Ui.button (TypedName Nothing) "Cancel"
            ]
        ]


{-| Where the arrows of all ends on this target landed. Their numbers are only
shown if there are few enough.
-}
shotArrows : Bool -> Spot -> Record -> List (Svg msg)
shotArrows showLabels spot record =
    let
        items =
            Dict.values record.scorecard
                |> List.filter (\end -> Round.spotOf end.rules == spot)
                |> List.concatMap .entries
                |> List.filterMap (\{ pos, arrow, single } -> Maybe.map (\place -> { arrow = Target.place spot place arrow, single = single }) pos)

        labels =
            if showLabels && List.length items <= ArrowLabels.most then
                ArrowLabels.view (Target.viewBox spot.face) { still = items, moving = [] }

            else
                []
    in
    labels ++ List.map (\{ arrow, single } -> Arrow.arrow [] { selected = False, color = Maybe.andThen .color single } arrow) items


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
            Round.shownArrows False record

        -- All that could be used, with the ones in this round first.
        allArrows =
            if Round.arrowsCanMix record then
                inRound
                    ++ List.filter (\arrow -> Round.allowsArrow record.kind arrow && not (List.member arrow inRound)) (Store.arrowChoices store)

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
                "Tap the target to place " ++ Words.plural missing "arrow"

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
        , if open.showNote || open.note /= "" then
            Notes.field
                { id = Model.endNoteId
                , hint = Notes.endHint
                , note = open.note
                , shots =
                    -- A free shoot always has a place for one more.
                    List.map (Maybe.map .label) <|
                        if record.kind == Free then
                            List.filter ((/=) Nothing) scores

                        else
                            scores
                , onChange = TypedNote
                }

          else
            Ui.button OpenedNote "Add a note"
        , if open.editing == Nothing then
            controls "Save end"

          else
            column [ width fill, spacing 8 ]
                [ controls "Save changes"
                , Ui.button CancelledEdit "Cancel"
                ]
        ]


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
                "There " ++ Words.isOrAre missingEnds ++ Words.plural missingEnds "end" ++ " still to shoot."

              else
                ""
            , if loose > 0 then
                "There " ++ Words.isOrAre loose ++ Words.plural loose "arrow" ++ " on the target not in a saved end, which will not count."

              else
                ""
            , if record.note /= "" && not (Round.isComplete record) then
                "You wrote a note for an end that is not saved."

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
                Layout.questionCard "Delete this round? This cannot be undone." DeletedRound "Delete round"

            ( Nothing, Just FinishRound ) ->
                Layout.questionCard
                    (String.join " " concerns ++ " Finish anyway?")
                    FinishedRound
                    "Finish round"

            ( Nothing, _ ) ->
                row [ spacing 8, width fill ]
                    [ if record.finished then
                        Ui.button ReopenedRound "Reopen round"

                      else if Dict.isEmpty record.scorecard then
                        none

                      else if Round.isComplete record then
                        none

                      else if not (List.isEmpty concerns) then
                        Ui.button (Asked FinishRound) "Finish round"

                      else
                        Ui.button FinishedRound "Finish round"
                    , el [ alignRight, width shrink ] (Ui.dangerButton (Asked DeleteRound) "Delete round")
                    ]
