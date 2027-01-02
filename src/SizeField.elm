module SizeField exposing (fromSize, toSize, view)

{-| To type in how large a target is, or choose a usual size. It can be left
empty.
-}

import Element exposing (Element, column, el, fill, px, spacing, text, width)
import Element.Font as Font
import Element.Input as Input
import Element.Region as Region
import Target exposing (Face)
import Ui


fromSize : Maybe Float -> String
fromSize =
    Maybe.map String.fromFloat >> Maybe.withDefault ""


{-| With a decimal point or comma, rounded to millimetres. Empty is no size,
which is fine.
-}
toSize : String -> Result String (Maybe Float)
toSize typed =
    if String.trim typed == "" then
        Ok Nothing

    else
        String.toFloat (String.replace "," "." (String.trim typed))
            |> Maybe.map (\number -> toFloat (round (number * 10)) / 10)
            |> Maybe.andThen
                (\size ->
                    if Target.isPossibleSize size then
                        Just (Ok (Just size))

                    else
                        Nothing
                )
            |> Maybe.withDefault (Err "A size from 5 to 200 cm")


{-| `hint` is shown when there is nothing to correct.
-}
view : (String -> msg) -> String -> Face -> String -> Element msg
view toMsg hint face typed =
    column [ width fill, spacing 8 ]
        [ Ui.option (Target.sizeLabel face ++ " in cm")
            (Input.text (width (px 80) :: Ui.decimalInputStyle)
                { onChange = toMsg
                , text = typed
                , placeholder = Nothing
                , label = Input.labelHidden "Target size in cm"
                }
                :: List.map
                    (\size -> Ui.choice (toSize typed == Ok (Just size)) (toMsg (fromSize (Just size))) (Target.sizeToString size))
                    (Target.usualSizes face)
            )
        , case toSize typed of
            Err problem ->
                el [ Font.size 14, Font.color Ui.colors.danger, Region.announce ] (text problem)

            Ok _ ->
                Ui.muted hint
        ]
