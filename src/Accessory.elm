module Accessory exposing (Accessory, Shot, decoder, encode, encodeShot, filledDecoder, kinds, shotDecoder, toShot)

{-| What can be attached to a bow, such as a sight.
-}

import Json.Decode as Decode exposing (Decoder)
import Json.Encode as Encode


{-| Only the name is required.
-}
type alias Accessory =
    { name : String
    , kind : Maybe String
    , notes : String
    }


{-| What a round keeps of it. It never changes, also not when the accessory gets
another name.
-}
type alias Shot =
    { id : String
    , name : String
    , kind : Maybe String
    }


toShot : String -> Accessory -> Shot
toShot id { name, kind } =
    Shot id name kind


{-| Prescribed rounds can forbid these. The names are stored, so they have to stay the
same.
-}
kinds : List String
kinds =
    [ "Sight", "Stabilizer", "Rest", "Plunger", "Clicker", "Peep sight", "String", "Limbs", "Grip", "Quiver", "Weight", "Other" ]


encode : Accessory -> List ( String, Encode.Value )
encode accessory =
    [ ( "name", Encode.string accessory.name )
    , ( "kind", encodeKind accessory.kind )
    , ( "notes", Encode.string accessory.notes )
    ]


encodeShot : Shot -> Encode.Value
encodeShot accessory =
    Encode.object
        [ ( "id", Encode.string accessory.id )
        , ( "name", Encode.string accessory.name )
        , ( "kind", encodeKind accessory.kind )
        ]


encodeKind : Maybe String -> Encode.Value
encodeKind =
    Maybe.map Encode.string >> Maybe.withDefault Encode.null


decoder : Decoder Accessory
decoder =
    Decode.map3 Accessory
        (Decode.field "name" filledDecoder)
        kindDecoder
        (Decode.field "notes" Decode.string)


shotDecoder : Decoder Shot
shotDecoder =
    Decode.map3 Shot
        (Decode.field "id" Decode.string)
        (Decode.field "name" filledDecoder)
        kindDecoder


kindDecoder : Decoder (Maybe String)
kindDecoder =
    Decode.field "kind" (Decode.nullable filledDecoder)


filledDecoder : Decoder String
filledDecoder =
    Decode.string
        |> Decode.andThen
            (\value ->
                if String.trim value == "" then
                    Decode.fail "An accessory without a name or kind"

                else
                    Decode.succeed value
            )
