module Units exposing (Units(..), all, decoder, describe, distance, encode, length, name, weight)

{-| Which units empty fields start with. Every field still has the other unit
too, as archers use both.
-}

import ArrowLength
import Distance
import Json.Decode as Decode exposing (Decoder)
import Json.Encode as Encode
import SingleArrow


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


describe : Units -> String
describe units =
    "These are chosen first: "
        ++ Distance.unitName (distance units)
        ++ " for distances, "
        ++ ArrowLength.unitName (length units)
        ++ " for arrow lengths and "
        ++ SingleArrow.unitName (weight units)
        ++ " for arrow weights. You can always use the other unit."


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
