module Page.FinishedRounds exposing (roundLink, view)

{-| All finished rounds.
-}

import Dict
import Element exposing (Element, alignRight, column, el, fill, none, paragraph, row, spacing, text, width)
import Element.Font as Font
import Model exposing (Model, Msg)
import Page.Layout as Layout
import Round exposing (Kind(..), Record)
import Round.Format as Format
import Round.Scorecard as Scorecard
import Route
import Store
import Target
import Time
import Ui
import Words


view : Model -> Element Msg
view model =
    Layout.narrowPage
        [ Layout.backLink Route.homeUrl "Home"
        , Layout.title "Finished rounds"
        , Layout.saveWarning model
        , case List.filter .finished (Store.newestFirst model.store) of
            [] ->
                Ui.muted "Rounds you finish are kept here."

            finished ->
                Layout.listCard "" (List.map (roundLink model.zone) finished)
        ]


roundLink : Time.Zone -> Record -> Element Msg
roundLink zone record =
    Layout.rowLink (Route.roundUrl record.id) <|
        row [ width fill, spacing 12 ]
            [ column [ width fill, spacing 6 ]
                [ paragraph [ Font.semiBold, Ui.breakWords ] [ text (Words.roundName record) ]
                , Ui.muted (Words.startedAt zone record)
                , case ( record.kind, Round.spots record ) of
                    ( Free, [ spot ] ) ->
                        Ui.muted (Target.describe spot)

                    ( Free, _ :: _ ) ->
                        Ui.muted "Several targets, sizes or distances"

                    _ ->
                        none
                , Ui.muted <|
                    case record.kind of
                        Free ->
                            Words.plural (Dict.size record.scorecard) "end" ++ ", " ++ Words.plural (Scorecard.arrowCount record.scorecard) "arrow"

                        Prescribed format ->
                            String.fromInt (Dict.size record.scorecard) ++ " of " ++ Words.plural (Format.endCount format) "end"
                ]
            , column [ alignRight, spacing 6 ]
                [ el [ alignRight, Font.size 22, Font.bold, Font.variant Font.tabularNumbers ]
                    (text (String.fromInt (Scorecard.total record.scorecard)))
                , el [ alignRight, Font.size 14, Ui.font Ui.Muted ]
                    (text (String.fromInt (Scorecard.xCount record.scorecard) ++ " X"))
                ]
            ]
