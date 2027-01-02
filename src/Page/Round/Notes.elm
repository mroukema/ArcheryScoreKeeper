module Page.Round.Notes exposing (field, view)

{-| The notes of the ends: to write them, and to read all of them together.
-}

import Dict
import Element exposing (Element, alignRight, column, el, fill, height, htmlAttribute, minimum, none, padding, paragraph, px, row, shrink, spacing, text, width)
import Element.Border as Border
import Element.Font as Font
import Element.Input as Input
import Html.Attributes as HtmlAttr
import Model exposing (Msg(..), NoteForm, OpenRound)
import Round exposing (Record)
import Round.Note as Note
import Round.Scorecard exposing (End)
import Ui


{-| A note being written, with buttons to name a shot. A shot that is not placed yet has
no score.
-}
field : { id : String, note : String, shots : List (Maybe String), onChange : String -> Msg } -> Element Msg
field { id, note, shots, onChange } =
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
        , Ui.muted "Write @1 for the first shot of the end, @2 for the second, and so on."
        ]


{-| Ends that can be opened on the target get their notes there, so that without any notes
this only has to be there once the round is done.
-}
view : Bool -> OpenRound -> Record -> Element Msg
view done open record =
    let
        noted =
            List.filter (\( _, end ) -> end.note /= "") (Dict.toList record.scorecard)

        canEdit =
            open.editing == Nothing && open.noteForm == Nothing

        addButton =
            Ui.button (ChangedNoteForm (Just { endNumber = Nothing, note = "" })) "Add a note to an end"
    in
    if Dict.isEmpty record.scorecard then
        none

    else if List.isEmpty noted && open.noteForm == Nothing then
        if done then
            addButton

        else
            none

    else
        Ui.card [ padding 0, spacing 0, Element.clip ]
            [ el [ padding 12 ] (Ui.heading "Notes")
            , column [ width fill ] (List.map (noteRow canEdit) noted)
            , case open.noteForm of
                Just form ->
                    line [ noteForm record form ]

                Nothing ->
                    if canEdit then
                        line [ addButton ]

                    else
                        none
            ]


line : List (Element msg) -> Element msg
line =
    column
        [ width fill
        , padding 12
        , spacing 12
        , Border.widthEach { top = 1, bottom = 0, left = 0, right = 0 }
        , Ui.border Ui.Line
        ]


noteRow : Bool -> ( Int, End ) -> Element Msg
noteRow canEdit ( endNumber, end ) =
    let
        name =
            "End " ++ String.fromInt endNumber
    in
    line
        [ row [ width fill, spacing 12 ]
            [ column [ width fill, spacing 6 ]
                (el [ Font.semiBold ] (text name)
                    :: (String.lines end.note
                            |> List.filter (String.trim >> (/=) "")
                            |> List.map (viewLine end)
                       )
                )
            , if canEdit then
                el [ alignRight, Element.alignTop ] <|
                    Ui.labelledButton ("Edit the note of end " ++ String.fromInt endNumber)
                        (ChangedNoteForm (Just { endNumber = Just endNumber, note = end.note }))
                        "Edit"

              else
                none
            ]
        ]


{-| With the score of every shot it names, and the number of the arrow.
-}
viewLine : End -> String -> Element msg
viewLine end content =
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
                                ++ (List.drop (number - 1) end.entries
                                        |> List.head
                                        |> Maybe.map describe
                                        |> Maybe.withDefault ""
                                   )
                            )
    in
    paragraph [ spacing 6, Ui.breakWords ] (List.map viewPart (Note.parse (List.length end.entries) content))


noteForm : Record -> NoteForm -> Element Msg
noteForm record form =
    let
        cancel =
            Ui.button (ChangedNoteForm Nothing) "Cancel"
    in
    case form.endNumber |> Maybe.andThen (\number -> Maybe.map (Tuple.pair number) (Dict.get number record.scorecard)) of
        Just ( endNumber, end ) ->
            column [ width fill, spacing 12 ]
                [ Ui.heading ("Note of end " ++ String.fromInt endNumber)
                , field
                    { id = Model.savedNoteId
                    , note = form.note
                    , shots = List.map (.score >> .label >> Just) end.entries
                    , onChange = \note -> ChangedNoteForm (Just { form | note = note })
                    }
                , row [ width fill, spacing 8 ] [ Ui.primaryButton SavedNote "Save note", cancel ]
                ]

        Nothing ->
            column [ width fill, spacing 12 ]
                [ Ui.option "Which end?"
                    (Dict.toList record.scorecard
                        |> List.map
                            (\( number, end ) ->
                                Ui.labelledButton ("End " ++ String.fromInt number)
                                    (AndContinued Model.savedNoteId (ChangedNoteForm (Just { endNumber = Just number, note = end.note })))
                                    (String.fromInt number)
                            )
                    )
                , cancel
                ]
