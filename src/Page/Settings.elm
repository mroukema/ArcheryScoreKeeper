module Page.Settings exposing (labelOption, labelSwitch, themeOption, view)

{-| Settings, and exporting and importing. The menu has some of the settings too.
-}

import Dict
import Element exposing (Element, column, fill, none, paragraph, spacing, text, width, wrappedRow)
import Model exposing (Model, Msg(..))
import Page.Layout as Layout
import Route
import Store exposing (Store)
import Ui
import Ui.Theme as Theme exposing (Theme)
import Units


view : Model -> Element Msg
view model =
    Layout.narrowPage
        [ Layout.backLink Route.homeUrl "Home"
        , Layout.title "Settings"
        , Layout.saveWarning model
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
            [ if model.store == Store.empty then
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


{-| Without them the target shows only the arrows, in their colors if they have them.
-}
labelSwitch : Store -> Element Msg
labelSwitch store =
    Ui.option "Numbers on the target"
        [ Ui.choice store.showLabels (ChoseLabels True) "Show"
        , Ui.choice (not store.showLabels) (ChoseLabels False) "Hide"
        ]
