module Page.Round.Scorecard exposing (view)

{-| The ends that were saved.
-}

import Arrow.Type exposing (ArrowType)
import Bow
import Dict
import Element exposing (Element, alignRight, alignTop, centerX, column, el, fill, none, padding, paddingXY, px, row, spacing, text, width, wrappedRow)
import Element.Border as Border
import Element.Font as Font
import Element.Input as Input
import Element.Region as Region
import Model exposing (Msg(..), OpenRound)
import Page.KitOptions as KitOptions
import Page.Layout exposing (Screen)
import Round exposing (Kind(..), Record)
import Round.Format as Format
import Round.Scorecard as Scorecard exposing (End)
import Target
import Ui
import Words


view : Screen -> OpenRound -> Record -> Element Msg
view screen open record =
    let
        total =
            Scorecard.total record.scorecard

        arrows =
            Scorecard.arrowCount record.scorecard

        mixed =
            { spots = List.length (Round.spots record) > 1
            , arrows = List.length (Round.arrowsUsed { record | currentEnd = [] }) > 1
            , bows = Round.bowsUsed record
            }

        canEdit =
            not record.finished && open.editing == Nothing && open.noteForm == Nothing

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
                            , Words.plural arrows "arrow"
                            , Words.oneDecimal (toFloat total / toFloat arrows) ++ " average"
                            ]
                , endColumns [ Font.size 13, Ui.font Ui.Muted, paddingXY 8 6 ]
                    { number = text "End"
                    , scores = text "Arrows"
                    , sum = text "Sum"
                    , running = text "Total"
                    }
                , column [ width fill ] rows
                , if canEdit then
                    el [ padding 12, width fill ] (Ui.muted "Tap an end to change it or to add a note.")

                  else
                    none
                ]
        ]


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
                            Ui.muted (KitOptions.bowNameAmong mixed.bows end.bow)

                          else
                            none
                        , if end.note /= "" then
                            Ui.muted "Has a note"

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
