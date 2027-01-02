module Page.Round.Notes exposing (endHint, field, view)

{-| The notes of the round and its ends: to write them, and to read all of them together.
-}

import Dict
import Element exposing (Element, alignRight, column, el, fill, height, htmlAttribute, minimum, none, padding, paragraph, px, row, shrink, spacing, text, width)
import Element.Border as Border
import Element.Font as Font
import Element.Input as Input
import Html.Attributes as HtmlAttr
import Model exposing (Msg(..), NoteForm, NoteSubject(..), OpenRound)
import Round exposing (Record)
import Round.Note as Note
import Round.Scorecard exposing (Entry)
import Ui


{-| A note being written, with buttons to name a shot. A shot that is not placed yet has
no score.
-}
field : { id : String, hint : String, note : String, shots : List (Maybe String), onChange : String -> Msg } -> Element Msg
field { id, hint, note, shots, onChange } =
    let
        shotButton index score =
            Ui.labelledButton ("Name shot " ++ String.fromInt (index + 1) ++ " in the note")
                (AndContinued id (onChange (Note.mention (index + 1) note)))
                ("@" ++ String.fromInt (index + 1) ++ Maybe.withDefault "" (Maybe.map (\label -> " (" ++ label ++ ")") score))
    in
    column [ width fill, spacing 8 ]
        [ Input.multiline
            (height (shrink |> minimum 80)
                :: htmlAttribute (HtmlAttr.id id)
                -- elm-ui only gives the text to start with, which the buttons below change.
                :: htmlAttribute (HtmlAttr.value note)
                :: Ui.inputStyle
            )
            { onChange = onChange
            , text = note
            , placeholder = Nothing
            , label = Input.labelAbove [ Font.semiBold ] (text "Note")
            , spellcheck = True
            }
        , if List.isEmpty shots then
            none

          else
            Element.wrappedRow [ width fill, spacing 8 ] (List.indexedMap shotButton shots)
        , Ui.muted hint
        ]


endHint : String
endHint =
    "Write @1 for the first shot of the end, @2 for the second, and so on."


{-| Ends that can be opened on the target get their notes there, so that the button for
them only has to be here once there are notes or the round is done.
-}
view : Bool -> OpenRound -> Record -> Element Msg
view done open record =
    let
        noted =
            List.filter (\( _, end ) -> end.note /= "") (Dict.toList record.scorecard)

        hasNotes =
            record.roundNote /= "" || not (List.isEmpty noted)

        canEdit =
            open.editing == Nothing && open.noteForm == Nothing

        buttons =
            List.filterMap identity
                [ if record.roundNote == "" then
                    Just (Ui.button (openForm WholeRound "") "Add a note to the round")

                  else
                    Nothing
                , if (done || hasNotes) && not (Dict.isEmpty record.scorecard) then
                    Just (Ui.button (ChangedNoteForm (Just { subject = EndToChoose, note = "" })) "Add a note to an end")

                  else
                    Nothing
                ]
    in
    if hasNotes || open.noteForm /= Nothing then
        Ui.card [ padding 0, spacing 0, Element.clip ]
            [ el [ padding 12 ] (Ui.heading "Notes")
            , if record.roundNote == "" then
                none

              else
                noteRow canEdit { name = "Whole round", edit = "Edit the note of the round", subject = WholeRound, note = record.roundNote, entries = [] }
            , column [ width fill ] <|
                List.map
                    (\( number, end ) ->
                        noteRow canEdit
                            { name = "End " ++ String.fromInt number
                            , edit = "Edit the note of end " ++ String.fromInt number
                            , subject = SavedEnd number
                            , note = end.note
                            , entries = end.entries
                            }
                    )
                    noted
            , case open.noteForm of
                Just form ->
                    line [ noteForm record form ]

                Nothing ->
                    if canEdit && not (List.isEmpty buttons) then
                        line [ Element.wrappedRow [ width fill, spacing 8 ] buttons ]

                    else
                        none
            ]

    else if canEdit then
        Element.wrappedRow [ width fill, spacing 8 ] buttons

    else
        none


openForm : NoteSubject -> String -> Msg
openForm subject note =
    AndContinued Model.savedNoteId (ChangedNoteForm (Just { subject = subject, note = note }))


line : List (Element msg) -> Element msg
line =
    column
        [ width fill
        , padding 12
        , spacing 12
        , Border.widthEach { top = 1, bottom = 0, left = 0, right = 0 }
        , Ui.border Ui.Line
        ]


noteRow : Bool -> { name : String, edit : String, subject : NoteSubject, note : String, entries : List Entry } -> Element Msg
noteRow canEdit { name, edit, subject, note, entries } =
    line
        [ row [ width fill, spacing 12 ]
            [ column [ width fill, spacing 6 ]
                (el [ Font.semiBold ] (text name)
                    :: (String.lines note
                            |> List.filter (String.trim >> (/=) "")
                            |> List.map (viewLine entries)
                       )
                )
            , if canEdit then
                el [ alignRight, Element.alignTop ] (Ui.labelledButton edit (openForm subject note) "Edit")

              else
                none
            ]
        ]


{-| With the score of every shot it names, and the number of the arrow.
-}
viewLine : List Entry -> String -> Element msg
viewLine entries content =
    let
        describe { score, single } =
            case single of
                Just { label } ->
                    " (" ++ score.label ++ ", arrow " ++ label ++ ")"

                Nothing ->
                    " (" ++ score.label ++ ")"

        viewPart part =
            case part of
                Note.Words words ->
                    text words

                Note.Shot number ->
                    el [ Font.semiBold, Ui.font Ui.Accent ] <|
                        text
                            ("@"
                                ++ String.fromInt number
                                ++ (List.drop (number - 1) entries
                                        |> List.head
                                        |> Maybe.map describe
                                        |> Maybe.withDefault ""
                                   )
                            )
    in
    paragraph [ spacing 6, Ui.breakWords ] (List.map viewPart (Note.parse (List.length entries) content))


noteForm : Record -> NoteForm -> Element Msg
noteForm record form =
    let
        cancel =
            Ui.button (ChangedNoteForm Nothing) "Cancel"

        write title hint entries =
            column [ width fill, spacing 12 ]
                [ Ui.heading title
                , field
                    { id = Model.savedNoteId
                    , hint = hint
                    , note = form.note
                    , shots = List.map (.score >> .label >> Just) entries
                    , onChange = \note -> ChangedNoteForm (Just { form | note = note })
                    }
                , row [ width fill, spacing 8 ] [ Ui.primaryButton SavedNote "Save note", cancel ]
                ]
    in
    case form.subject of
        WholeRound ->
            write "Note of the round" "About the whole round, such as the weather." []

        SavedEnd endNumber ->
            write ("Note of end " ++ String.fromInt endNumber)
                endHint
                (Dict.get endNumber record.scorecard |> Maybe.map .entries |> Maybe.withDefault [])

        EndToChoose ->
            column [ width fill, spacing 12 ]
                [ Ui.option "Which end?"
                    (Dict.toList record.scorecard
                        |> List.map
                            (\( number, end ) ->
                                Ui.labelledButton ("End " ++ String.fromInt number) (openForm (SavedEnd number) end.note) (String.fromInt number)
                            )
                    )
                , cancel
                ]
