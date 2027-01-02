module Page.BuildRound exposing (view)

{-| To make or change a prescribed round.
-}

import Element exposing (Element, none)
import Model exposing (Draft, Model, Msg(..), Question(..))
import Page.FormatForm as FormatForm
import Page.Layout as Layout
import Route
import Store exposing (TypeOf(..))
import Ui


view : Model -> Draft -> Element Msg
view model draft =
    Layout.narrowPage
        [ Layout.backLink Route.newRoundUrl "New round"
        , Layout.title <|
            if draft.id == Nothing then
                "Create a prescribed round"

            else
                "Edit prescribed round"
        , Element.map FormMsg (FormatForm.view { categories = Store.typesOf BowCategory model.store, accessories = Store.typesOf AccessoryType model.store } (Store.partTypes model.store) draft.form)
        , case FormatForm.toFormat draft.form of
            Ok format ->
                Ui.primaryButton (SavedFormat format) "Save prescribed round"

            Err _ ->
                none
        , if draft.id == Nothing then
            none

          else if model.confirming == Just DeleteFormat then
            Layout.questionCard "Delete this prescribed round? Rounds you already shot with it are kept." DeletedFormat "Delete"

          else
            Ui.dangerButton (Asked DeleteFormat) "Delete prescribed round"
        ]
