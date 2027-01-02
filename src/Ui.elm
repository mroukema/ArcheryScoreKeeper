module Ui exposing (Color(..), arrowNumber, background, border, breakWords, button, card, chipButton, choice, colorChoice, dangerButton, decimalInputStyle, expander, font, heading, hoverBackground, hoverFont, inputStyle, labelledButton, lineOptions, linkButton, muted, notice, numberInputStyle, option, partChoices, primaryButton, scoreChip)

{-| The look of the app: colors, buttons and score chips.
-}

import Arrow.Color as ArrowColor exposing (ArrowColor)
import Arrow.Part exposing (PartType)
import Element exposing (Attribute, Element, centerX, centerY, el, fill, height, htmlAttribute, minimum, padding, paddingXY, paragraph, px, rgb255, rgba255, shrink, spacing, text, width, wrappedRow)
import Element.Background as Background
import Element.Border as Border
import Element.Font as Font
import Element.Input as Input
import Element.Region as Region
import Html.Attributes as HtmlAttr
import Target exposing (Face, Rules)
import Target.Types exposing (Score)


{-| What a color is for. style.css has the colors themselves, for light and dark. They
cannot be here, as elm-ui has no colors that change with the theme.
-}
type Color
    = Page
    | Surface
    | Ink
    | Muted
    | Line
    | Accent
    | AccentStrong
    | OnAccent
    | Highlight
    | Danger


background : Color -> Attribute msg
background =
    colorClass "background"


border : Color -> Attribute msg
border =
    colorClass "border"


font : Color -> Attribute msg
font =
    colorClass "font"


hoverBackground : Color -> Attribute msg
hoverBackground =
    colorClass "hover-background"


hoverBorder : Color -> Attribute msg
hoverBorder =
    colorClass "hover-border"


hoverFont : Color -> Attribute msg
hoverFont =
    colorClass "hover-font"


{-| Every combination that is used has to be in style.css.
-}
colorClass : String -> Color -> Attribute msg
colorClass property color =
    let
        name =
            case color of
                Page ->
                    "page"

                Surface ->
                    "surface"

                Ink ->
                    "ink"

                Muted ->
                    "muted"

                Line ->
                    "line"

                Accent ->
                    "accent"

                AccentStrong ->
                    "accent-strong"

                OnAccent ->
                    "on-accent"

                Highlight ->
                    "highlight"

                Danger ->
                    "danger"
    in
    htmlAttribute (HtmlAttr.class (property ++ "-" ++ name))


card : List (Attribute msg) -> List (Element msg) -> Element msg
card attributes =
    Element.column
        ([ width fill
         , padding 12
         , spacing 12
         , background Surface
         , Border.rounded 10
         , Border.width 1
         , border Line
         ]
            ++ attributes
        )


heading : String -> Element msg
heading title =
    el [ Region.heading 2, Font.size 18, Font.semiBold ] (text title)


muted : String -> Element msg
muted content =
    paragraph [ Font.size 14, font Muted, spacing 4 ] [ text content ]


notice : List (Element msg) -> Element msg
notice =
    Element.column
        [ width fill
        , padding 12
        , spacing 10
        , background Highlight
        , Border.rounded 10
        , Font.size 16
        , Region.announce
        ]



-- Buttons


{-| For what the user wrote, which can have words that are wider than a phone.
-}
breakWords : Attribute msg
breakWords =
    htmlAttribute (HtmlAttr.class "break-words")


{-| A small button that shows or hides what is below it.
-}
expander : Bool -> msg -> String -> Element msg
expander isOpen msg label =
    Input.button
        [ paddingXY 0 12
        , font Accent
        , Region.description label
        , hoverFont AccentStrong
        , htmlAttribute
            (HtmlAttr.attribute "aria-expanded" <|
                if isOpen then
                    "true"

                else
                    "false"
            )
        ]
        { onPress = Just msg
        , label =
            Element.row [ spacing 6 ]
                [ text label
                , el
                    [ Font.size 12
                    , Element.rotate <|
                        if isOpen then
                            pi

                        else
                            0
                    ]
                    (text "▼")
                ]
        }


{-| Large enough to hit with a finger.
-}
buttonShape : List (Attribute msg)
buttonShape =
    [ height (shrink |> minimum 44)
    , paddingXY 16 10
    , Border.rounded 8
    , Border.width 1
    , Font.size 16
    , Font.center
    ]


plain : List (Attribute msg)
plain =
    [ background Surface
    , border Line
    , font Accent
    , hoverBorder Accent
    ]


primary : List (Attribute msg)
primary =
    [ background Accent
    , border Accent
    , font OnAccent
    , Font.semiBold
    , hoverBackground AccentStrong
    ]


styledButton : List (Attribute msg) -> msg -> String -> Element msg
styledButton style msg label =
    Input.button (htmlAttribute (HtmlAttr.class "wrapping-label") :: buttonShape ++ style)
        { onPress = Just msg, label = el [ centerX, centerY ] (text label) }


button : msg -> String -> Element msg
button =
    styledButton plain


primaryButton : msg -> String -> Element msg
primaryButton =
    styledButton (width fill :: primary)


dangerButton : msg -> String -> Element msg
dangerButton =
    styledButton
        [ background Surface
        , border Line
        , font Danger
        , hoverBorder Danger
        ]


{-| Looks like the primary button, but goes to another page.
-}
linkButton : String -> String -> Element msg
linkButton url label =
    Element.link (buttonShape ++ (width fill :: primary))
        { url = url, label = el [ centerX, centerY ] (text label) }


{-| One of a few buttons of which one is chosen.
-}
choice : Bool -> msg -> String -> Element msg
choice chosen msg label =
    styledButton
        (htmlAttribute
            (HtmlAttr.attribute "aria-pressed" <|
                if chosen then
                    "true"

                else
                    "false"
            )
            :: (if chosen then
                    primary

                else
                    plain
               )
        )
        msg
        label


{-| One of the colors an arrow can have.
-}
colorChoice : Bool -> msg -> ArrowColor -> Element msg
colorChoice chosen msg color =
    Input.button
        [ padding 3
        , Border.rounded 24
        , Border.width 3
        , if chosen then
            border Accent

          else
            Border.color (rgba255 0 0 0 0)
        , Region.description (ArrowColor.name color)
        , htmlAttribute
            (HtmlAttr.attribute "aria-pressed" <|
                if chosen then
                    "true"

                else
                    "false"
            )
        ]
        { onPress = Just msg
        , label =
            el
                [ width (px 32)
                , height (px 32)
                , Border.rounded 16
                , Border.width 1
                , border Muted
                , Background.color (arrowColor color)
                ]
                Element.none
        }


arrowColor : ArrowColor -> Element.Color
arrowColor color =
    let
        ( red, green, blue ) =
            ArrowColor.toRgb color
    in
    rgb255 red green blue


{-| The number of an arrow, on its color if it has one.
-}
arrowNumber : List (Attribute msg) -> { a | label : String, color : Maybe ArrowColor } -> Element msg
arrowNumber attributes { label, color } =
    el
        (attributes
            ++ (case color of
                    Just used ->
                        [ Background.color (arrowColor used)
                        , Font.color (arrowColor (ArrowColor.onTop used))
                        , Border.rounded 5
                        , Border.width 1
                        , border Muted
                        , paddingXY 5 1
                        ]

                    Nothing ->
                        []
               )
        )
        (text label)


{-| For a button that shows only a symbol.
-}
labelledButton : String -> msg -> String -> Element msg
labelledButton description =
    styledButton (Region.description description :: plain)


{-| A question with the buttons to answer it.
-}
option : String -> List (Element msg) -> Element msg
option name choices =
    Element.column [ width fill, spacing 8 ]
        [ paragraph [ Font.semiBold ] [ text name ]
        , wrappedRow [ width fill, spacing 8 ] choices
        ]


{-| Any number of types of an arrow part. Chosen ones that are not known, such as
deleted ones, can still be seen and left out.
-}
partChoices : List PartType -> List PartType -> (List PartType -> msg) -> List (Element msg)
partChoices known chosen toMsg =
    let
        isIn types partType =
            List.any (\other -> other.id == partType.id) types

        toggle partType =
            if isIn chosen partType then
                List.filter (\other -> other.id /= partType.id) chosen

            else
                chosen ++ [ partType ]
    in
    List.map (\partType -> choice (isIn chosen partType) (toMsg (toggle partType)) partType.name)
        (known ++ List.filter (not << isIn known) chosen)


{-| What an arrow that touches a line scores. Not every target has an X.
-}
lineOptions : (Rules -> msg) -> Rules -> Element msg
lineOptions toMsg rules =
    let
        upOrDown name isDown change =
            option name
                [ choice (not isDown) (toMsg (change False)) "Scores up"
                , choice isDown (toMsg (change True)) "Scores down"
                ]

        otherLines name =
            upOrDown name rules.linesDown (\down -> { rules | linesDown = down })
    in
    if Target.hasX rules.face then
        Element.column [ width fill, spacing 16 ]
            [ upOrDown "An arrow touching the X line" rules.innerX (\down -> { rules | innerX = down })
            , otherLines "An arrow touching any other line"
            ]

    else
        otherLines "An arrow touching a line"


{-| elm-ui puts classes on another part than the one with the border, so these colors
have to suit both light and dark.
-}
inputStyle : List (Attribute msg)
inputStyle =
    [ Border.rounded 8, Background.color (rgba255 0 0 0 0), Border.color (rgba255 110 140 150 0.5), paddingXY 12 12, Font.size 16 ]


{-| Phones then show a keyboard with numbers and a decimal point or comma.
-}
decimalInputStyle : List (Attribute msg)
decimalInputStyle =
    inputStyle ++ [ Font.center, htmlAttribute (HtmlAttr.attribute "inputmode" "decimal") ]


{-| Phones then show a keyboard with numbers.
-}
numberInputStyle : List (Attribute msg)
numberInputStyle =
    inputStyle ++ [ Font.center, htmlAttribute (HtmlAttr.attribute "inputmode" "numeric") ]



-- Scores


{-| Around a score chip, to select its arrow.
-}
chipButton : { selected : Bool, description : String, onPress : msg } -> Element msg -> Element msg
chipButton { selected, description, onPress } chip =
    Input.button
        [ Border.rounded 23
        , Border.width 3
        , if selected then
            border Accent

          else
            Border.color (rgba255 0 0 0 0)
        , Region.description description
        ]
        { onPress = Just onPress, label = chip }


{-| A score in the color of its ring on the target, or an empty place for an
arrow still to be shot.
-}
scoreChip : Int -> Face -> Maybe Score -> Element msg
scoreChip size face maybeScore =
    let
        shape =
            [ width (px size)
            , height (px size)
            , Border.rounded (size // 2)
            , Border.width 1
            , Font.size (size // 2)
            , Font.semiBold
            ]
    in
    case maybeScore of
        Just score ->
            let
                -- The same in the dark, like the target.
                ( ring, ink ) =
                    case Target.ringColor face score of
                        Just "black" ->
                            ( "#1c1c1c", rgb255 255 255 255 )

                        Just color ->
                            ( color, rgb255 20 36 42 )

                        Nothing ->
                            ( "#dde4e6", rgb255 20 36 42 )
            in
            el
                (shape
                    ++ [ Border.color (Element.rgba 0 0 0 0.3)
                       , Font.color ink
                       , htmlAttribute (HtmlAttr.style "background-color" ring)
                       ]
                )
                (el [ centerX, centerY ] (text score.label))

        Nothing ->
            el (shape ++ [ Border.dashed, border Muted ]) Element.none
