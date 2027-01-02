module ArrowType exposing (ArrowType, decoder, describe, encode, fromTyped, parseDiameter, radius, standard, toString)

{-| The arrows a shooter uses. The diameter matters for touching a line,
the rest only for the rules of a round.
-}

import ArrowPart exposing (Fletching, Shaft, Tip)
import Decoding
import Json.Decode as Decode exposing (Decoder)
import Json.Encode as Encode


{-| The diameter is in millimetres and the length in inches, as arrows are sold.
The length and the parts do not have to be filled in.
-}
type alias ArrowType =
    { name : String
    , diameter : Float
    , length : Maybe Float
    , shaft : Maybe Shaft
    , tip : Maybe Tip
    , fletching : Maybe Fletching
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


toString : ArrowType -> String
toString { name, diameter } =
    name ++ ", " ++ String.fromFloat diameter ++ " mm"


{-| Everything but the name.
-}
describe : ArrowType -> String
describe arrow =
    let
        name part =
            Maybe.map (ArrowPart.nameOf part >> String.toLower)
    in
    (String.fromFloat arrow.diameter ++ " mm")
        :: List.filterMap identity
            [ Maybe.map (\length -> String.fromFloat length ++ " in") arrow.length
            , name ArrowPart.shaft arrow.shaft
            , name ArrowPart.tip arrow.tip
            , name ArrowPart.fletching arrow.fletching
            ]
        |> String.join ", "


isPossible : Float -> Bool
isPossible diameter =
    diameter >= 2 && diameter <= 15


isPossibleLength : Float -> Bool
isPossibleLength length =
    length >= 10 && length <= 40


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


{-| It can be left empty.
-}
parseLength : String -> Result String (Maybe Float)
parseLength typed =
    if String.trim typed == "" then
        Ok Nothing

    else
        case parseNumber typed of
            Just length ->
                if isPossibleLength length then
                    Ok (Just length)

                else
                    Err "The length has to be from 10 to 40 inches."

            Nothing ->
                Err "Enter the length in inches, or leave it empty."


{-| From a form with the name, diameter and length as typed. The problem is what to tell
the user.
-}
fromTyped : { a | name : String, diameter : String, length : String, shaft : Maybe Shaft, tip : Maybe Tip, fletching : Maybe Fletching } -> Result String ArrowType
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
            (parseLength typed.length)


encode : ArrowType -> Encode.Value
encode arrow =
    let
        encodePart part =
            Maybe.map (ArrowPart.encode part) >> Maybe.withDefault Encode.null
    in
    Encode.object
        [ ( "name", Encode.string arrow.name )
        , ( "diameter", Encode.float arrow.diameter )
        , ( "length", Maybe.withDefault Encode.null (Maybe.map Encode.float arrow.length) )
        , ( "shaft", encodePart ArrowPart.shaft arrow.shaft )
        , ( "tip", encodePart ArrowPart.tip arrow.tip )
        , ( "fletching", encodePart ArrowPart.fletching arrow.fletching )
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
        (Decoding.optional "length" (Decode.nullable Decode.float) Nothing)
        (partDecoder "shaft" ArrowPart.shaft)
        (partDecoder "tip" ArrowPart.tip)
        (partDecoder "fletching" ArrowPart.fletching)
        |> Decode.andThen
            (\arrow ->
                if isPossible arrow.diameter && Maybe.withDefault True (Maybe.map isPossibleLength arrow.length) then
                    Decode.succeed arrow

                else
                    Decode.fail "Unexpected size of an arrow"
            )
