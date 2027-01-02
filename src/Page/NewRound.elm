module Page.NewRound exposing (view)

{-| To start a round.
-}

import Arrow.Type as ArrowType exposing (ArrowType)
import Bow
import Dict
import Element exposing (Element, column, el, fill, link, none, padding, paragraph, row, spacing, text, width)
import Element.Border as Border
import Element.Font as Font
import Element.Region as Region
import Model exposing (Model, Msg(..))
import Page.KitOptions as KitOptions
import Page.Layout as Layout
import Round exposing (Kind(..))
import Round.Format as Format exposing (Format)
import Route
import Store
import Ui


view : Model -> Element Msg
view model =
    let
        custom =
            Dict.values model.store.formats
                |> List.sortBy (.format >> .name >> String.toLower)
    in
    Layout.narrowPage
        [ Layout.backLink Route.homeUrl "Home"
        , Layout.title "New round"
        , Ui.card []
            [ KitOptions.arrowOption (Store.arrowChoices model.store) ChoseArrowForNext (Model.nextArrow model)
            , KitOptions.arrowsLink
            ]
        , if Dict.isEmpty model.store.bows then
            none

          else
            Ui.card []
                [ KitOptions.bowOption (KitOptions.allBows model.store) ChoseBowForNext (Model.nextBow model)
                , KitOptions.presetOption model.store Free AttachedPreset (Model.nextBow model)
                , KitOptions.bowsLink
                ]
        , Ui.card []
            [ Ui.heading "Free shoot"
            , Ui.muted "Any number of ends, with as many arrows as you like. You can change the target, its size, the distance and the bow between ends."
            , Ui.primaryButton (StartedRound Free) "Start free shoot"
            ]
        , Ui.card [ padding 0, spacing 0, Element.clip ]
            (column [ width fill, padding 12, spacing 12 ]
                [ Ui.heading "Your prescribed rounds"
                , if List.isEmpty custom then
                    Ui.muted "Set the targets, sizes, distances, ends and arrows of a round once, then start it from here."

                  else
                    none
                , Ui.linkButton Route.buildUrl "Create a prescribed round"
                ]
                :: List.map (\{ id, format } -> formatRow (Model.nextArrow model) (Model.nextBow model) (Just id) format) custom
            )
        , Ui.card [ padding 0, spacing 0, Element.clip ]
            (el [ padding 12 ] (Ui.heading "Ready-made rounds")
                :: List.map (formatRow (Model.nextArrow model) (Model.nextBow model) Nothing) Format.builtIn
            )
        ]


{-| The user's own have an id, and can be changed. It can only be started with
a bow and arrows it allows.
-}
formatRow : ArrowType -> Maybe Bow.Shot -> Maybe String -> Format -> Element Msg
formatRow arrow bow customId format =
    let
        problems =
            Round.arrowProblems (Prescribed format) arrow

        bowProblems =
            Round.bowProblems (Prescribed format) bow

        problem content =
            paragraph [ Font.size 14, Ui.font Ui.Danger ] [ text content ]

        allowed =
            List.isEmpty problems && List.isEmpty bowProblems
    in
    row
        [ width fill
        , padding 12
        , spacing 12
        , Border.widthEach { top = 1, bottom = 0, left = 0, right = 0 }
        , Ui.border Ui.Line
        ]
        [ column [ width fill, spacing 6 ]
            [ paragraph [ Font.semiBold ] [ text format.name ]
            , Ui.muted (Format.describe format)
            , if List.isEmpty problems then
                none

              else
                problem ("Not with " ++ ArrowType.toString arrow ++ ": " ++ String.join ", " problems ++ ". Choose other arrows above.")
            , if List.isEmpty bowProblems then
                none

              else
                case bow of
                    Just used ->
                        problem ("Not with " ++ Bow.toString used ++ ": " ++ String.join ", " bowProblems ++ ". Choose another bow above, or change this one.")

                    Nothing ->
                        problem "Choose the bow you shoot it with first. You can add yours under Bows in the menu."
            ]
        , case customId of
            Just id ->
                link [ padding 12, Ui.font Ui.Accent, Region.description ("Edit " ++ format.name) ]
                    { url = Route.editUrl id, label = text "Edit" }

            Nothing ->
                none
        , if allowed then
            Ui.labelledButton ("Start " ++ format.name) (StartedRound (Prescribed format)) "Start"

          else
            none
        ]
