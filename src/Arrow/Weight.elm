module Arrow.Weight exposing (Kind(..), Unit(..), Weight, compare, decoder, encode, parse, toString, unitName, units)

{-| What an arrow or its tip weighs.
-}

import Json.Decode as Decode exposing (Decoder)
import Json.Encode as Encode


type alias Weight =
    { amount : Float
    , unit : Unit
    }


type Unit
    = Grains
    | Grams


{-| This only decides which weights are possible.
-}
type Kind
    = WholeArrow
    | Tip


units : List Unit
units =
    [ Grains, Grams ]


unitName : Unit -> String
unitName unit =
    case unit of
        Grains ->
            "gr"

        Grams ->
            "g"


toString : Weight -> String
toString { amount, unit } =
    String.fromFloat amount ++ " " ++ unitName unit


{-| The lightest and heaviest, about the same in both units.
-}
range : Kind -> Unit -> ( Float, Float )
range kind unit =
    case ( kind, unit ) of
        ( WholeArrow, Grains ) ->
            ( 50, 2000 )

        ( WholeArrow, Grams ) ->
            ( 3, 130 )

        ( Tip, Grains ) ->
            ( 10, 1000 )

        ( Tip, Grams ) ->
            ( 0.6, 65 )


isPossible : Kind -> Weight -> Bool
isPossible kind { amount, unit } =
    amount >= Tuple.first (range kind unit) && amount <= Tuple.second (range kind unit)


{-| With a decimal point or comma. It can be left empty. The problem is what to tell
the user.
-}
parse : Kind -> Unit -> String -> Result String (Maybe Weight)
parse kind unit typed =
    let
        name =
            case kind of
                WholeArrow ->
                    "weight"

                Tip ->
                    "tip weight"
    in
    if String.trim typed == "" then
        Ok Nothing

    else
        case String.toFloat (String.replace "," "." (String.trim typed)) of
            Just number ->
                let
                    weight =
                        Weight (toFloat (round (number * 100)) / 100) unit
                in
                if isPossible kind weight then
                    Ok (Just weight)

                else
                    Err
                        ("The "
                            ++ name
                            ++ " has to be from "
                            ++ String.fromFloat (Tuple.first (range kind unit))
                            ++ " to "
                            ++ toString (Weight (Tuple.second (range kind unit)) unit)
                            ++ "."
                        )

            Nothing ->
                Err ("Enter the " ++ name ++ " as a number, or leave it empty.")


{-| How far a measured weight is from the target, in the unit it was measured in.
-}
compare : { target : Weight, measured : Weight } -> String
compare { target, measured } =
    let
        inUnit =
            case ( target.unit, measured.unit ) of
                ( Grains, Grams ) ->
                    target.amount / grainsInGram

                ( Grams, Grains ) ->
                    target.amount * grainsInGram

                _ ->
                    target.amount

        -- A tenth of a grain is less than a hundredth of a gram.
        precision =
            case measured.unit of
                Grains ->
                    10

                Grams ->
                    100

        difference =
            toFloat (round ((measured.amount - inUnit) * precision)) / precision
    in
    if difference == 0 then
        "on target"

    else
        toString (Weight (abs difference) measured.unit)
            ++ (if difference > 0 then
                    " over target"

                else
                    " under target"
               )


grainsInGram : Float
grainsInGram =
    15.4324


encode : Weight -> Encode.Value
encode { amount, unit } =
    Encode.object
        [ ( "amount", Encode.float amount )
        , ( "unit", Encode.string (unitName unit) )
        ]


decoder : Kind -> Decoder Weight
decoder kind =
    Decode.map2 Weight
        (Decode.field "amount" Decode.float)
        (Decode.field "unit" Decode.string
            |> Decode.andThen
                (\name ->
                    case List.filter (\unit -> unitName unit == name) units of
                        unit :: _ ->
                            Decode.succeed unit

                        [] ->
                            Decode.fail ("Unknown unit " ++ name)
                )
        )
        |> Decode.andThen
            (\weight ->
                if isPossible kind weight then
                    Decode.succeed weight

                else
                    Decode.fail "Unexpected weight"
            )
