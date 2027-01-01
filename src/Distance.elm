module Distance exposing (Distance, Unit(..), decoder, encode, fromAmount, most, toString, unitName, units)

{-| How far away a target is.
-}

import Json.Decode as Decode exposing (Decoder)
import Json.Encode as Encode


type alias Distance =
    { amount : Int
    , unit : Unit
    }


type Unit
    = Metres
    | Yards


units : List Unit
units =
    [ Metres, Yards ]


most : Int
most =
    200


fromAmount : Unit -> Int -> Maybe Distance
fromAmount unit amount =
    if amount >= 1 && amount <= most then
        Just (Distance amount unit)

    else
        Nothing


toString : Distance -> String
toString { amount, unit } =
    String.fromInt amount ++ " " ++ unitName unit


unitName : Unit -> String
unitName unit =
    case unit of
        Metres ->
            "m"

        Yards ->
            "yd"


encode : Distance -> Encode.Value
encode { amount, unit } =
    Encode.object
        [ ( "amount", Encode.int amount )
        , ( "unit", Encode.string (unitName unit) )
        ]


decoder : Decoder Distance
decoder =
    Decode.map2 fromAmount
        (Decode.field "unit" unitDecoder)
        (Decode.field "amount" Decode.int)
        |> Decode.andThen (Maybe.map Decode.succeed >> Maybe.withDefault (Decode.fail "Unexpected distance"))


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
