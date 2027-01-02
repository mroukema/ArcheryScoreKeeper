module Arrow.Length exposing (Length, Unit(..), decoder, encode, fromTyped, toString, unitName, units)

{-| How long an arrow is. What exactly is measured is up to the archer.
-}

import Json.Decode as Decode exposing (Decoder)
import Json.Encode as Encode


type alias Length =
    { amount : Float
    , unit : Unit
    }


type Unit
    = Inches
    | Centimetres


units : List Unit
units =
    [ Inches, Centimetres ]


unitName : Unit -> String
unitName unit =
    case unit of
        Inches ->
            "in"

        Centimetres ->
            "cm"


toString : Length -> String
toString { amount, unit } =
    String.fromFloat amount ++ " " ++ unitName unit


{-| The shortest and longest, about the same in both units.
-}
range : Unit -> ( Float, Float )
range unit =
    case unit of
        Inches ->
            ( 10, 40 )

        Centimetres ->
            ( 25, 102 )


isPossible : Length -> Bool
isPossible { amount, unit } =
    amount >= Tuple.first (range unit) && amount <= Tuple.second (range unit)


{-| The problem is what to tell the user.
-}
fromTyped : Unit -> Maybe Float -> Result String Length
fromTyped unit number =
    case Maybe.map (\amount -> Length amount unit) number of
        Just length ->
            if isPossible length then
                Ok length

            else
                Err
                    ("The length has to be from "
                        ++ String.fromFloat (Tuple.first (range unit))
                        ++ " to "
                        ++ toString (Length (Tuple.second (range unit)) unit)
                        ++ "."
                    )

        Nothing ->
            Err "Enter the length as a number, or leave it empty."


encode : Length -> Encode.Value
encode { amount, unit } =
    Encode.object
        [ ( "amount", Encode.float amount )
        , ( "unit", Encode.string (unitName unit) )
        ]


{-| At first lengths were a number of inches.
-}
decoder : Decoder Length
decoder =
    Decode.oneOf
        [ Decode.map (\amount -> Length amount Inches) Decode.float
        , Decode.map2 Length
            (Decode.field "amount" Decode.float)
            (Decode.field "unit" unitDecoder)
        ]
        |> Decode.andThen
            (\length ->
                if isPossible length then
                    Decode.succeed length

                else
                    Decode.fail "Unexpected length"
            )


unitDecoder : Decoder Unit
unitDecoder =
    Decode.string
        |> Decode.andThen
            (\name ->
                case List.filter (\unit -> unitName unit == name) units of
                    unit :: _ ->
                        Decode.succeed unit

                    [] ->
                        Decode.fail ("Unknown unit " ++ name)
            )
