module Page.Layout exposing (Screen, backLink, listCard, narrowPage, questionCard, rowLink, saveWarning, title, topBar)

{-| What the pages have in common.
-}

import Element exposing (Element, alignRight, centerX, centerY, column, el, fill, height, htmlAttribute, link, maximum, none, padding, paddingXY, paragraph, px, row, spacing, text, width)
import Element.Border as Border
import Element.Font as Font
import Element.Input as Input
import Element.Region as Region
import Html.Attributes as HtmlAttr
import Model exposing (Model, Msg(..))
import Ui


type alias Screen =
    { width : Int
    , height : Int
    }


{-| A single column that does not get too wide to read.
-}
narrowPage : List (Element Msg) -> Element Msg
narrowPage =
    column [ width (fill |> maximum 560), centerX, padding 12, spacing 16 ]


saveWarning : Model -> Element Msg
saveWarning model =
    if model.saveFailed then
        Ui.notice
            [ paragraph [] [ text "This browser could not save your last change. Export your rounds under Settings before closing the app." ] ]

    else
        none


{-| The top of every page.
-}
topBar : Element Msg -> Element Msg
topBar content =
    row [ width fill, spacing 12 ]
        [ el [ width fill ] content
        , Input.button
            [ alignRight
            , paddingXY 0 12
            , Ui.font Ui.Accent
            , Ui.hoverFont Ui.AccentStrong
            , htmlAttribute (HtmlAttr.id Model.menuButtonId)
            , htmlAttribute (HtmlAttr.attribute "aria-haspopup" "dialog")
            ]
            { onPress = Just OpenedMenu
            , label =
                row [ spacing 8 ]
                    [ column [ spacing 4, centerY ] (List.repeat 3 (el [ width (px 18), height (px 2), Ui.background Ui.Accent ] none))
                    , text "Menu"
                    ]
            }
        ]


backLink : String -> String -> Element Msg
backLink url name =
    topBar <|
        link [ paddingXY 0 12, Ui.font Ui.Accent, Ui.hoverFont Ui.AccentStrong ]
            { url = url, label = text ("‹ " ++ name) }


title : String -> Element msg
title content =
    paragraph [ Region.heading 1, Font.size 24, Font.bold, Ui.breakWords ] [ text content ]


{-| Rows with a line between them. The name can be empty.
-}
listCard : String -> List (Element Msg) -> Element Msg
listCard name rows =
    Ui.card [ padding 0, spacing 0, Element.clip ] <|
        if name == "" then
            rows

        else
            el [ padding 12 ] (Ui.heading name) :: rows


{-| A row of a card that goes to another page.
-}
rowLink : String -> Element Msg -> Element Msg
rowLink url content =
    link
        [ width fill
        , paddingXY 12 14
        , Border.widthEach { top = 1, bottom = 0, left = 0, right = 0 }
        , Ui.border Ui.Line
        , Ui.hoverBackground Ui.Page
        ]
        { url = url, label = content }


{-| To be confirmed or cancelled.
-}
questionCard : String -> Msg -> String -> Element Msg
questionCard content msg label =
    Ui.card []
        [ paragraph [] [ text content ]
        , row [ spacing 8 ] [ Ui.dangerButton msg label, Ui.button CancelledQuestion "Cancel" ]
        ]
