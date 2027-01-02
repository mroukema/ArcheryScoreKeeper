module Units exposing (Units(..), all, bowLength, decoder, describe, distance, drawWeight, encode, length, name, weight)

{-| Which units empty fields start with. Every field still has the other unit
too, as archers use both.
-}

import Arrow.Length as ArrowLength
import Arrow.Single as SingleArrow
import Bow
import Distance
import Json.Decode as Decode exposing (Decoder)
import Json.Encode as Encode


{-| `Mixed` is what many archers use.
-}
type Units
    = Mixed
    | Metric
    | Imperial


all : List Units
all =
    [ Mixed, Metric, Imperial ]


name : Units -> String
name units =
    case units of
        Mixed ->
            "Mixed"

        Metric ->
            "Metric"

        Imperial ->
            "Imperial"


distance : Units -> Distance.Unit
distance units =
    if units == Imperial then
        Distance.Yards

    else
        Distance.Metres


length : Units -> ArrowLength.Unit
length units =
    if units == Metric then
        ArrowLength.Centimetres

    else
        ArrowLength.Inches


weight : Units -> SingleArrow.WeightUnit
weight units =
    if units == Metric then
        SingleArrow.Grams

    else
        SingleArrow.Grains


bowLength : Units -> Bow.Unit
bowLength units =
    if units == Metric then
        Bow.Centimetres

    else
        Bow.Inches


drawWeight : Units -> Bow.Unit
drawWeight units =
    if units == Metric then
        Bow.Kilograms

    else
        Bow.Pounds


describe : Units -> String
describe units =
    "These are chosen first: "
        ++ Distance.unitName (distance units)
        ++ " for distances, "
        ++ ArrowLength.unitName (length units)
        ++ " for lengths of arrows and bows, "
        ++ SingleArrow.unitName (weight units)
        ++ " for arrow weights and "
        ++ Bow.unitName (drawWeight units)
        ++ " for draw weights. You can always use the other unit."


encode : Units -> Encode.Value
encode units =
    Encode.string (String.toLower (name units))


decoder : Decoder Units
decoder =
    Decode.string
        |> Decode.andThen
            (\id ->
                case List.filter (\units -> String.toLower (name units) == id) all of
                    units :: _ ->
                        Decode.succeed units

                    [] ->
                        Decode.fail ("Unknown units " ++ id)
            )
