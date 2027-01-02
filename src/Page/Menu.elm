module Page.Menu exposing (view)

{-| The menu that every page has.
-}

import Element exposing (Element, alignRight, column, el, fill, height, htmlAttribute, link, none, padding, paddingXY, px, row, spacing, text, width)
import Element.Background as Background
import Element.Border as Border
import Element.Events
import Element.Font as Font
import Element.Input as Input
import Element.Region as Region
import Html
import Html.Attributes as HtmlAttr
import Html.Events
import Json.Decode as Decode
import Model exposing (Model, Msg(..), Page(..))
import Page.Equipment as EquipmentPage
import Page.Settings
import Route
import Ui


{-| On the right, in front of the page. Pressing beside it closes it.
-}
view : Model -> Element Msg
view model =
    let
        item url name isCurrent =
            link
                ([ width fill
                 , paddingXY 12 14
                 , Border.rounded 8
                 , Ui.font Ui.Accent
                 , Ui.hoverBackground Ui.Page
                 , htmlAttribute (Html.Events.preventDefaultOn "click" (Decode.succeed ( LeftMenu url, True )))
                 ]
                    ++ (if isCurrent then
                            [ Ui.background Ui.Page, Font.semiBold, htmlAttribute (HtmlAttr.attribute "aria-current" "page") ]

                        else
                            []
                       )
                )
                { url = url, label = text name }

        isSection section =
            case model.page of
                EquipmentPage page ->
                    page.section == section

                _ ->
                    False

        isArrows =
            case model.page of
                ArrowsPage _ ->
                    True

                NumberedPage _ ->
                    True

                _ ->
                    False
    in
    row [ width fill, height fill ]
        [ el [ width fill, height fill, Background.color (Element.rgba 0 0 0 0.5), Element.Events.onClick ClosedMenu ] none
        , column
            [ width (px 290)
            , height fill
            , padding 12
            , spacing 16
            , Ui.background Ui.Surface
            , Element.scrollbarY
            , htmlAttribute (HtmlAttr.style "overscroll-behavior" "contain")
            , htmlAttribute (HtmlAttr.attribute "role" "dialog")
            , htmlAttribute (HtmlAttr.attribute "aria-modal" "true")
            , Region.description "Menu"
            ]
            [ row [ width fill ]
                [ el [ paddingXY 12 0 ] (Ui.heading "Menu")
                , Input.button
                    [ alignRight, padding 12, Ui.font Ui.Accent, Ui.hoverFont Ui.AccentStrong, htmlAttribute (HtmlAttr.id Model.closeMenuId) ]
                    { onPress = Just ClosedMenu, label = text "Close" }
                ]
            , column [ width fill, Region.navigation ]
                [ item Route.homeUrl "Home" (model.page == Home)
                , item Route.newRoundUrl "New round" (model.page == NewRound)
                , item Route.arrowsUrl "Arrows" isArrows
                , item Route.bowsUrl "Bows" (isSection EquipmentPage.Bows)
                , item Route.accessoriesUrl "Accessories" (isSection EquipmentPage.Accessories)
                , item Route.settingsUrl "Settings" (model.page == SettingsPage)
                ]
            , column
                [ width fill
                , paddingXY 12 16
                , spacing 16
                , Border.widthEach { top = 1, bottom = 0, left = 0, right = 0 }
                , Ui.border Ui.Line
                ]
                [ Page.Settings.themeOption model.theme
                , Page.Settings.labelOption model.store
                ]
            ]
        ]
