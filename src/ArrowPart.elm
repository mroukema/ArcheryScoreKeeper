module ArrowPart exposing (Fletching(..), Part, Shaft(..), Tip(..), decoder, encode, fletching, nameOf, shaft, tip)

{-| What an arrow is made of.
-}

import Json.Decode as Decode exposing (Decoder)
import Json.Encode as Encode


type Shaft
    = Wood
    | Aluminum
    | CarbonFiber
    | CarbonComposite
    | Fiberglass


type Tip
    = FieldPoint
    | TargetPoint
    | Broadhead
    | Blunt
    | Judo


type Fletching
    = Feather
    | FluFlu
    | PlasticVane
    | Aerovane
    | SpinVane
    | BareShaft


{-| Everything one part of an arrow can be. The ids are stored, so they have to
stay the same.
-}
type alias Part a =
    { label : String
    , options : List { value : a, id : String, name : String }
    }


shaft : Part Shaft
shaft =
    { label = "Shaft"
    , options =
        [ { value = Wood, id = "wood", name = "Wood" }
        , { value = Aluminum, id = "aluminum", name = "Aluminum" }
        , { value = CarbonFiber, id = "carbonFiber", name = "Carbon fiber" }
        , { value = CarbonComposite, id = "carbonComposite", name = "Carbon composite" }
        , { value = Fiberglass, id = "fiberglass", name = "Fiberglass" }
        ]
    }


tip : Part Tip
tip =
    { label = "Tip"
    , options =
        [ { value = FieldPoint, id = "fieldPoint", name = "Field point" }
        , { value = TargetPoint, id = "targetPoint", name = "Target point" }
        , { value = Broadhead, id = "broadhead", name = "Broadhead" }
        , { value = Blunt, id = "blunt", name = "Blunt" }
        , { value = Judo, id = "judo", name = "Judo" }
        ]
    }


fletching : Part Fletching
fletching =
    { label = "Fletching"
    , options =
        [ { value = Feather, id = "feather", name = "Feather" }
        , { value = FluFlu, id = "fluFlu", name = "Flu-flu" }
        , { value = PlasticVane, id = "plasticVane", name = "Plastic vane" }
        , { value = Aerovane, id = "aerovane", name = "Aerovane" }
        , { value = SpinVane, id = "spinVane", name = "Spin vane" }
        , { value = BareShaft, id = "bareShaft", name = "Bare shaft" }
        ]
    }


nameOf : Part a -> a -> String
nameOf part value =
    List.filter (\option -> option.value == value) part.options
        |> List.head
        |> Maybe.map .name
        |> Maybe.withDefault ""


encode : Part a -> a -> Encode.Value
encode part value =
    List.filter (\option -> option.value == value) part.options
        |> List.head
        |> Maybe.map (.id >> Encode.string)
        |> Maybe.withDefault Encode.null


decoder : Part a -> Decoder a
decoder part =
    Decode.string
        |> Decode.andThen
            (\id ->
                case List.filter (\option -> option.id == id) part.options of
                    option :: _ ->
                        Decode.succeed option.value

                    [] ->
                        Decode.fail ("Unknown " ++ part.label ++ " " ++ id)
            )
