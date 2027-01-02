module Arrow.Type exposing (ArrowType, Placed, decoder, describe, encode, fromTyped, parseDiameter, standard, toString)

{-| The arrows a shooter uses. The diameter matters for touching a line,
the rest only for the rules of a round.
-}

import Arrow.Length as ArrowLength exposing (Length)
import Arrow.Part as ArrowPart exposing (Part(..), PartType)
import Arrow.Single exposing (Tag)
import Arrow.Weight as Weight exposing (Weight)
import Decoding
import Json.Decode as Decode exposing (Decoder)
import Json.Encode as Encode
import Target.Types exposing (FloatPosition)


{-| The diameter is in millimetres. Only the name and diameter have to be filled in.

The weights are what the arrows are meant to have. What each one really weighs is kept
with its number. The spine is a text, as it is a number for most shafts but a range of
pounds for wood.

-}
type alias ArrowType =
    { name : String
    , diameter : Float
    , length : Maybe Length
    , spine : String
    , weight : Maybe Weight
    , tipWeight : Maybe Weight
    , shaft : Maybe PartType
    , tip : Maybe PartType
    , fletching : Maybe PartType
    }


{-| An arrow on the target, and which one it was if the shooter numbers them.
-}
type alias Placed =
    { pos : FloatPosition
    , arrow : ArrowType
    , single : Maybe Tag
    }


{-| What every arrow was before shooters could set up their own.
-}
standard : ArrowType
standard =
    { name = "Standard"
    , diameter = 6.5
    , length = Nothing
    , spine = ""
    , weight = Nothing
    , tipWeight = Nothing
    , shaft = Nothing
    , tip = Nothing
    , fletching = Nothing
    }


toString : ArrowType -> String
toString { name, diameter } =
    name ++ ", " ++ String.fromFloat diameter ++ " mm"


{-| Everything but the name.
-}
describe : ArrowType -> String
describe arrow =
    let
        partName part =
            Maybe.map (.name >> String.toLower) (ArrowPart.get part arrow)

        tip =
            case ( arrow.tipWeight, partName Tip ) of
                ( Just weight, name ) ->
                    Just (Weight.toString weight ++ " " ++ Maybe.withDefault "tip" name)

                ( Nothing, name ) ->
                    name
    in
    List.filterMap identity
        [ Just (String.fromFloat arrow.diameter ++ " mm")
        , Maybe.map ArrowLength.toString arrow.length
        , if arrow.spine == "" then
            Nothing

          else
            Just ("spine " ++ arrow.spine)
        , Maybe.map Weight.toString arrow.weight
        , partName Shaft
        , tip
        , partName Fletching
        ]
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


{-| It has to fit in a line with the rest.
-}
mostForSpine : Int
mostForSpine =
    12


{-| From a form with everything but the parts as typed. Only the name and diameter are
needed. The problem is what to tell the user.
-}
fromTyped :
    { a
        | name : String
        , diameter : String
        , length : String
        , lengthUnit : ArrowLength.Unit
        , spine : String
        , weight : String
        , weightUnit : Weight.Unit
        , tipWeight : String
        , tipWeightUnit : Weight.Unit
        , shaft : Maybe PartType
        , tip : Maybe PartType
        , fletching : Maybe PartType
    }
    -> Result String ArrowType
fromTyped typed =
    let
        name =
            String.trim typed.name

        spine =
            String.trim typed.spine
    in
    if name == "" then
        Err "Give the arrows a name to save them."

    else if String.length name > 20 then
        -- It has to fit on a button on a small phone.
        Err "The name can have up to 20 characters."

    else if String.length spine > mostForSpine then
        Err ("The spine can have up to " ++ String.fromInt mostForSpine ++ " characters.")

    else
        Result.map4
            (\diameter length weight tipWeight ->
                { name = name
                , diameter = diameter
                , length = length
                , spine = spine
                , weight = weight
                , tipWeight = tipWeight
                , shaft = typed.shaft
                , tip = typed.tip
                , fletching = typed.fletching
                }
            )
            (parseDiameter typed.diameter)
            (if String.trim typed.length == "" then
                Ok Nothing

             else
                Result.map Just (ArrowLength.fromTyped typed.lengthUnit (parseNumber typed.length))
            )
            (Weight.parse Weight.WholeArrow typed.weightUnit typed.weight)
            (Weight.parse Weight.Tip typed.tipWeightUnit typed.tipWeight)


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
        , ( "spine", Encode.string arrow.spine )
        , ( "weight", orNull Weight.encode arrow.weight )
        , ( "tipWeight", orNull Weight.encode arrow.tipWeight )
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
    Decode.map8 ArrowType
        (Decode.field "name" Decode.string)
        (Decode.field "diameter" Decode.float)
        (Decoding.optional "length" (Decode.nullable ArrowLength.decoder) Nothing)
        (Decoding.optional "spine" Decode.string "")
        (Decoding.optional "weight" (Decode.nullable (Weight.decoder Weight.WholeArrow)) Nothing)
        (Decoding.optional "tipWeight" (Decode.nullable (Weight.decoder Weight.Tip)) Nothing)
        (partDecoder "shaft" Shaft)
        (partDecoder "tip" Tip)
        |> Decode.andThen (\withFletching -> Decode.map withFletching (partDecoder "fletching" Fletching))
        |> Decode.andThen
            (\arrow ->
                if isPossible arrow.diameter && String.length arrow.spine <= mostForSpine then
                    Decode.succeed arrow

                else
                    Decode.fail "Unexpected diameter or spine"
            )
