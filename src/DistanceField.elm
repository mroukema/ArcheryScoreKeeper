module DistanceField exposing (Model, fromDistance, toDistance, view)

{-| To type in a distance, which can be left empty.
-}

import Distance exposing (Distance, Unit)
import Element exposing (Element, el, none, px, spacing, text, width, wrappedRow)
import Element.Font as Font
import Element.Input as Input
import Element.Region as Region
import Ui


type alias Model =
    { typed : String
    , unit : Unit
    }


{-| The unit is for when there is no distance yet.
-}
fromDistance : Unit -> Maybe Distance -> Model
fromDistance usualUnit maybeDistance =
    case maybeDistance of
        Just { amount, unit } ->
            { typed = String.fromInt amount, unit = unit }

        Nothing ->
            { typed = "", unit = usualUnit }


{-| Empty is no distance, which is fine. Anything that is not a distance is an
error.
-}
toDistance : Model -> Result String (Maybe Distance)
toDistance { typed, unit } =
    if String.trim typed == "" then
        Ok Nothing

    else
        case String.toInt (String.trim typed) |> Maybe.andThen (Distance.fromAmount unit) of
            Just distance ->
                Ok (Just distance)

            Nothing ->
                Err ("A whole number from 1 to " ++ String.fromInt Distance.most)


view : (Model -> msg) -> Model -> Element msg
view toMsg model =
    Element.column [ spacing 8 ]
        [ el [ Font.semiBold ] (text "Distance")
        , wrappedRow [ spacing 8 ]
            (Input.text (width (px 80) :: Ui.numberInputStyle)
                { onChange = \typed -> toMsg { model | typed = typed }
                , text = model.typed
                , placeholder = Nothing
                , label = Input.labelHidden "Distance"
                }
                :: List.map
                    (\unit -> Ui.choice (model.unit == unit) (toMsg { model | unit = unit }) (Distance.unitName unit))
                    Distance.units
            )
        , case toDistance model of
            Err problem ->
                el [ Font.size 14, Font.color Ui.colors.danger, Region.announce ] (text problem)

            Ok _ ->
                none
        ]
