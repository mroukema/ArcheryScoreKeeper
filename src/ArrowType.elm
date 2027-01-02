module ArrowType exposing (ArrowType, decoder, encode, fromTyped, radius, standard, toString)

{-| The arrows a shooter uses. The diameter matters for touching a line.
-}

import Json.Decode as Decode exposing (Decoder)
import Json.Encode as Encode


{-| The diameter is in millimetres.
-}
type alias ArrowType =
    { name : String
    , diameter : Float
    }


{-| What every arrow was before shooters could set up their own.
-}
standard : ArrowType
standard =
    { name = "Standard"
    , diameter = 6.5
    }


{-| In target units. These are 5 mm, as on a ten ring target of 40 cm.
-}
radius : ArrowType -> Float
radius { diameter } =
    diameter / 2 / 5


toString : ArrowType -> String
toString { name, diameter } =
    name ++ ", " ++ String.fromFloat diameter ++ " mm"


isPossible : Float -> Bool
isPossible diameter =
    diameter >= 2 && diameter <= 15


{-| From a name and diameter as typed, with a decimal point or comma. The
problem is what to tell the user.
-}
fromTyped : String -> String -> Result String ArrowType
fromTyped name typed =
    case String.toFloat (String.replace "," "." (String.trim typed)) of
        Just diameter ->
            if String.trim name == "" then
                Err "Give the arrows a name to save them."

            else if String.length (String.trim name) > 20 then
                -- It has to fit on a button on a small phone.
                Err "The name can have up to 20 characters."

            else if isPossible diameter then
                Ok (ArrowType (String.trim name) (toFloat (round (diameter * 100)) / 100))

            else
                Err "The diameter has to be from 2 to 15 mm."

        Nothing ->
            Err "Enter a name, and the diameter in millimetres."


encode : ArrowType -> Encode.Value
encode { name, diameter } =
    Encode.object
        [ ( "name", Encode.string name )
        , ( "diameter", Encode.float diameter )
        ]


decoder : Decoder ArrowType
decoder =
    Decode.map2 ArrowType
        (Decode.field "name" Decode.string)
        (Decode.field "diameter" Decode.float)
        |> Decode.andThen
            (\arrow ->
                if isPossible arrow.diameter then
                    Decode.succeed arrow

                else
                    Decode.fail "Unexpected diameter"
            )
