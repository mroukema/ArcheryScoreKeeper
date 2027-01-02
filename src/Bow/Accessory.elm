module Bow.Accessory exposing (Accessory, Preset, Shot, builtInKinds, decoder, encode, encodePreset, encodeShot, kindDecoder, presetDecoder, shotDecoder, toShot)

{-| What can be attached to a bow, such as a sight.
-}

import Arrow.Part as ArrowPart exposing (PartType)
import Json.Decode as Decode exposing (Decoder)
import Json.Encode as Encode


{-| Only the name is required.
-}
type alias Accessory =
    { name : String
    , kind : Maybe PartType
    , notes : String
    }


{-| A set of accessories to swap to quickly, by their ids. Bows have the presets that
can be used for them.
-}
type alias Preset =
    { name : String
    , accessories : List String
    }


{-| What a round keeps of it. It never changes, also not when the accessory gets
another name.
-}
type alias Shot =
    { id : String
    , name : String
    , kind : Maybe PartType
    }


toShot : String -> Accessory -> Shot
toShot id { name, kind } =
    Shot id name kind


{-| Prescribed rounds can forbid these. The user can add more, in the same way as
types of arrow parts. The ids are stored, so they have to stay the same.
-}
builtInKinds : List PartType
builtInKinds =
    [ PartType "sight" "Sight" []
    , PartType "stabilizer" "Stabilizer" []
    , PartType "rest" "Rest" []
    , PartType "plunger" "Plunger" []
    , PartType "clicker" "Clicker" []
    , PartType "peepSight" "Peep sight" []
    , PartType "string" "String" []
    , PartType "limbs" "Limbs" []
    , PartType "grip" "Grip" []
    , PartType "quiver" "Quiver" []
    , PartType "weight" "Weight" []
    ]


encode : Accessory -> List ( String, Encode.Value )
encode accessory =
    [ ( "name", Encode.string accessory.name )
    , ( "kind", encodeKind accessory.kind )
    , ( "notes", Encode.string accessory.notes )
    ]


encodePreset : Preset -> List ( String, Encode.Value )
encodePreset { name, accessories } =
    [ ( "name", Encode.string name )
    , ( "accessories", Encode.list Encode.string accessories )
    ]


encodeShot : Shot -> Encode.Value
encodeShot accessory =
    Encode.object
        [ ( "id", Encode.string accessory.id )
        , ( "name", Encode.string accessory.name )
        , ( "kind", encodeKind accessory.kind )
        ]


encodeKind : Maybe PartType -> Encode.Value
encodeKind =
    Maybe.map ArrowPart.encode >> Maybe.withDefault Encode.null


decoder : Decoder Accessory
decoder =
    Decode.map3 Accessory
        (Decode.field "name" nameDecoder)
        (Decode.field "kind" (Decode.nullable kindDecoder))
        (Decode.field "notes" Decode.string)


shotDecoder : Decoder Shot
shotDecoder =
    Decode.map3 Shot
        (Decode.field "id" Decode.string)
        (Decode.field "name" nameDecoder)
        (Decode.field "kind" (Decode.nullable kindDecoder))


presetDecoder : Decoder Preset
presetDecoder =
    Decode.map2 Preset
        (Decode.field "name" nameDecoder)
        (Decode.field "accessories" (Decode.list Decode.string))


kindDecoder : Decoder PartType
kindDecoder =
    ArrowPart.typeDecoder "type of accessory" builtInKinds


nameDecoder : Decoder String
nameDecoder =
    Decode.string
        |> Decode.andThen
            (\value ->
                if String.trim value == "" then
                    Decode.fail "An accessory without a name"

                else
                    Decode.succeed value
            )
