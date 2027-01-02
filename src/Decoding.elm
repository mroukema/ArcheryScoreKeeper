module Decoding exposing (optional)

{-| For data that earlier versions of the app did not have.
-}

import Json.Decode as Decode exposing (Decoder)


{-| A missing field gives the default. If the field is there it has to be right.
-}
optional : String -> Decoder a -> a -> Decoder a
optional name decoder default =
    Decode.maybe (Decode.field name Decode.value)
        |> Decode.andThen
            (\found ->
                case found of
                    Just _ ->
                        Decode.field name decoder

                    Nothing ->
                        Decode.succeed default
            )
