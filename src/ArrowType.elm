module ArrowType exposing (ArrowType, Placed, at, decoder, describe, encode, fromTyped, parseDiameter, radius, standard, toString)

{-| The arrows a shooter uses. The diameter matters for touching a line,
the rest only for the rules of a round.
-}

import ArrowLength exposing (Length)
import ArrowPart exposing (Part(..), PartType)
import Decoding
import Json.Decode as Decode exposing (Decoder)
import Json.Encode as Encode
import Types exposing (ArrowSpec, FloatPosition)


{-| The diameter is in millimetres.
The length and the parts do not have to be filled in.
-}
type alias ArrowType =
    { name : String
    , diameter : Float
    , length : Maybe Length
    , shaft : Maybe PartType
    , tip : Maybe PartType
    , fletching : Maybe PartType
    }


{-| An arrow on the target.
-}
type alias Placed =
    { pos : FloatPosition
    , arrow : ArrowType
    }


{-| What every arrow was before shooters could set up their own.
-}
standard : ArrowType
standard =
    { name = "Standard"
    , diameter = 6.5
    , length = Nothing
    , shaft = Nothing
    , tip = Nothing
    , fletching = Nothing
    }


{-| In target units. These are 5 mm, as on a ten ring target of 40 cm.
-}
radius : ArrowType -> Float
radius { diameter } =
    diameter / 2 / 5


{-| As it is drawn and scored.
-}
at : FloatPosition -> ArrowType -> ArrowSpec
at pos arrow =
    ArrowSpec (radius arrow) pos


toString : ArrowType -> String
toString { name, diameter } =
    name ++ ", " ++ String.fromFloat diameter ++ " mm"


{-| Everything but the name.
-}
describe : ArrowType -> String
describe arrow =
    (String.fromFloat arrow.diameter ++ " mm")
        :: List.filterMap identity
            (Maybe.map ArrowLength.toString arrow.length
                :: List.map (\part -> Maybe.map (.name >> String.toLower) (ArrowPart.get part arrow)) ArrowPart.parts
            )
        |> String.join ", "


isPossible : Float -> Bool
isPossible diameter =
    diameter >= 2 && diameter <= 15


{-| With a decimal point or comma, rounded to 2 decimals.
-}
parseNumber : String -> Maybe Float
parseNumber typed =
    String.toFloat (String.replace "," "." (String.trim typed))
        |> Maybe.map (\number -> toFloat (round (number * 100)) / 100)


parseDiameter : String -> Result String Float
parseDiameter typed =
    case parseNumber typed of
        Just diameter ->
            if isPossible diameter then
                Ok diameter

            else
                Err "The diameter has to be from 2 to 15 mm."

        Nothing ->
            Err "Enter the diameter in millimetres."


{-| From a form with the name, diameter and length as typed. The length can be left
empty. The problem is what to tell the user.
-}
fromTyped : { a | name : String, diameter : String, length : String, lengthUnit : ArrowLength.Unit, shaft : Maybe PartType, tip : Maybe PartType, fletching : Maybe PartType } -> Result String ArrowType
fromTyped typed =
    let
        name =
            String.trim typed.name
    in
    if name == "" then
        Err "Give the arrows a name to save them."

    else if String.length name > 20 then
        -- It has to fit on a button on a small phone.
        Err "The name can have up to 20 characters."

    else
        Result.map2 (\diameter length -> ArrowType name diameter length typed.shaft typed.tip typed.fletching)
            (parseDiameter typed.diameter)
            (if String.trim typed.length == "" then
                Ok Nothing

             else
                Result.map Just (ArrowLength.fromTyped typed.lengthUnit (parseNumber typed.length))
            )


encode : ArrowType -> Encode.Value
encode arrow =
    let
        orNull toValue =
            Maybe.map toValue >> Maybe.withDefault Encode.null
    in
    Encode.object
        [ ( "name", Encode.string arrow.name )
        , ( "diameter", Encode.float arrow.diameter )
        , ( "length", orNull ArrowLength.encode arrow.length )
        , ( "shaft", orNull ArrowPart.encode arrow.shaft )
        , ( "tip", orNull ArrowPart.encode arrow.tip )
        , ( "fletching", orNull ArrowPart.encode arrow.fletching )
        ]


decoder : Decoder ArrowType
decoder =
    let
        partDecoder name part =
            Decoding.optional name (Decode.nullable (ArrowPart.decoder part)) Nothing
    in
    Decode.map6 ArrowType
        (Decode.field "name" Decode.string)
        (Decode.field "diameter" Decode.float)
        (Decoding.optional "length" (Decode.nullable ArrowLength.decoder) Nothing)
        (partDecoder "shaft" Shaft)
        (partDecoder "tip" Tip)
        (partDecoder "fletching" Fletching)
        |> Decode.andThen
            (\arrow ->
                if isPossible arrow.diameter then
                    Decode.succeed arrow

                else
                    Decode.fail "Unexpected diameter"
            )
