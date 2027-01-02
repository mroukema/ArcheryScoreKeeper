module Ui exposing (arrowNumber, button, card, chipButton, choice, colorChoice, colors, dangerButton, decimalInputStyle, heading, inputStyle, labelledButton, linkButton, muted, notice, numberInputStyle, option, partChoices, primaryButton, scoreChip, xLineOption)

{-| The look of the app: colors, buttons and score chips.
-}

import ArrowColor exposing (ArrowColor)
import ArrowPart exposing (PartType)
import Element exposing (Attribute, Element, centerX, centerY, el, fill, height, htmlAttribute, minimum, mouseOver, padding, paddingXY, paragraph, px, rgb255, rgba255, shrink, spacing, text, width, wrappedRow)
import Element.Background as Background
import Element.Border as Border
import Element.Font as Font
import Element.Input as Input
import Element.Region as Region
import Html.Attributes as HtmlAttr
import Target exposing (Face, Rules)
import Types exposing (Score)


colors =
    { page = rgb255 234 240 241
    , surface = rgb255 255 255 255
    , ink = rgb255 20 36 42
    , muted = rgb255 84 102 109
    , line = rgb255 207 218 221
    , accent = rgb255 11 99 116
    , accentDark = rgb255 7 74 87
    , highlight = rgb255 255 243 168
    , danger = rgb255 176 32 28
    }


card : List (Attribute msg) -> List (Element msg) -> Element msg
card attributes =
    Element.column
        ([ width fill
         , padding 12
         , spacing 12
         , Background.color colors.surface
         , Border.rounded 10
         , Border.width 1
         , Border.color colors.line
         ]
            ++ attributes
        )


heading : String -> Element msg
heading title =
    el [ Region.heading 2, Font.size 18, Font.semiBold ] (text title)


muted : String -> Element msg
muted content =
    paragraph [ Font.size 14, Font.color colors.muted, spacing 4 ] [ text content ]


notice : List (Element msg) -> Element msg
notice =
    Element.column
        [ width fill
        , padding 12
        , spacing 10
        , Background.color colors.highlight
        , Border.rounded 10
        , Font.size 16
        , Region.announce
        ]



-- Buttons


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
    [ Background.color colors.surface
    , Border.color colors.line
    , Font.color colors.accent
    , mouseOver [ Border.color colors.accent ]
    ]


primary : List (Attribute msg)
primary =
    [ Background.color colors.accent
    , Border.color colors.accent
    , Font.color colors.surface
    , Font.semiBold
    , mouseOver [ Background.color colors.accentDark ]
    ]


styledButton : List (Attribute msg) -> msg -> String -> Element msg
styledButton style msg label =
    Input.button (buttonShape ++ style)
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
        [ Background.color colors.surface
        , Border.color colors.line
        , Font.color colors.danger
        , mouseOver [ Border.color colors.danger ]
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
        , Border.color <|
            if chosen then
                colors.accent

            else
                rgba255 0 0 0 0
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
                , Border.color colors.muted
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
                        , Border.color colors.muted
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
        [ el [ Font.semiBold ] (text name)
        , wrappedRow [ spacing 8 ] choices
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


{-| Nothing to choose for a target without an X.
-}
xLineOption : (Rules -> msg) -> Rules -> Element msg
xLineOption toMsg rules =
    if Target.hasX rules.face then
        option "An arrow touching the X line"
            [ choice (not rules.innerX) (toMsg { rules | innerX = False }) "Scores up"
            , choice rules.innerX (toMsg { rules | innerX = True }) "Scores down"
            ]

    else
        Element.none


inputStyle : List (Attribute msg)
inputStyle =
    [ Border.rounded 8, Border.color colors.line, paddingXY 12 12, Font.size 16 ]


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
        , Border.color <|
            if selected then
                colors.accent

            else
                Element.rgba 0 0 0 0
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
                ( background, ink ) =
                    case Target.ringColor face score of
                        Just "black" ->
                            ( "#1c1c1c", colors.surface )

                        Just color ->
                            ( color, colors.ink )

                        Nothing ->
                            ( "#dde4e6", colors.ink )
            in
            el
                (shape
                    ++ [ Border.color (Element.rgba 0 0 0 0.3)
                       , Font.color ink
                       , htmlAttribute (HtmlAttr.style "background-color" background)
                       ]
                )
                (el [ centerX, centerY ] (text score.label))

        Nothing ->
            el (shape ++ [ Border.dashed, Border.color colors.muted ]) Element.none
