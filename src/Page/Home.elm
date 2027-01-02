module Page.Home exposing (view)

{-| The first page.
-}

import Arrow.Type as ArrowType
import Bow
import Dict
import Element exposing (Element, alignRight, centerX, column, el, fill, none, paddingXY, paragraph, row, spacing, text, width)
import Element.Font as Font
import Model exposing (Model, Msg(..))
import Page.FinishedRounds
import Page.Layout as Layout
import Route
import Store exposing (Store)
import Ui
import Words


view : Model -> Element Msg
view model =
    let
        ( finished, unfinished ) =
            List.partition .finished (Store.newestFirst model.store)

        shown =
            5
    in
    Layout.narrowPage
        -- Without serifs the first letter looks like an L.
        [ Layout.topBar (el [ width fill, paddingXY 0 12, Font.family [ Font.typeface "Georgia", Font.typeface "Noto Serif", Font.serif ] ] (Layout.title "Iocheaira"))
        , Layout.saveWarning model
        , unreadableWarning model
        , Ui.linkButton Route.newRoundUrl "Start a new round"
        , if List.isEmpty unfinished then
            none

          else
            Layout.listCard "In progress" (List.map (Page.FinishedRounds.roundLink model.zone) unfinished)
        , if List.isEmpty finished then
            Ui.card []
                [ Ui.heading "Finished rounds"
                , Ui.muted "Rounds you finish are kept here. If you have an export from another device, you can import it under Settings."
                ]

          else
            Layout.listCard "Finished rounds" <|
                List.map (Page.FinishedRounds.roundLink model.zone) (List.take shown finished)
                    ++ (if List.length finished > shown then
                            [ Layout.rowLink Route.finishedUrl (el [ centerX, Ui.font Ui.Accent ] (text ("Show all " ++ String.fromInt (List.length finished)))) ]

                        else
                            []
                       )
        , kitCard model.store
        ]


kitCard : Store -> Element Msg
kitCard store =
    let
        item url name about =
            Layout.rowLink url <|
                row [ width fill, spacing 12 ]
                    [ column [ width fill, spacing 6 ]
                        [ el [ Font.semiBold ] (text name)
                        , Ui.muted about
                        ]
                    , el [ alignRight, Ui.font Ui.Accent ] (text "›")
                    ]
    in
    Layout.listCard "Your kit"
        [ item Route.arrowsUrl "Arrows" ("Default: " ++ ArrowType.toString (Store.defaultArrow store))
        , item Route.bowsUrl "Bows" <|
            case Store.bowFor store store.defaultBow of
                Just bow ->
                    "Default: " ++ Bow.toString bow

                Nothing ->
                    if Dict.isEmpty store.bows then
                        "Keep track of which bow you shoot with"

                    else
                        Words.plural (Dict.size store.bows) "bow"
        , item Route.accessoriesUrl "Accessories" <|
            if Dict.isEmpty store.accessories then
                "Sights, stabilizers and more for your bows"

            else
                String.join ", " <|
                    Words.plural (Dict.size store.accessories) "accessory"
                        :: (if Dict.isEmpty store.presets then
                                []

                            else
                                [ Words.plural (Dict.size store.presets) "preset" ]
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
