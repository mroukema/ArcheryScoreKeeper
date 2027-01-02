module Arrow.Part exposing (Part(..), PartType, accepts, allowed, builtIn, custom, decoder, encode, get, mapAllowed, mapPart, nameOfId, normalize, partDecoder, partId, partLabel, parts, set, setAllowed, typeDecoder)

{-| What an arrow is made of. The user can add types of each part.
-}

import Json.Decode as Decode exposing (Decoder)
import Json.Encode as Encode


type Part
    = Shaft
    | Tip
    | Fletching


parts : List Part
parts =
    [ Shaft, Tip, Fletching ]


partLabel : Part -> String
partLabel part =
    case part of
        Shaft ->
            "Shaft"

        Tip ->
            "Tip"

        Fletching ->
            "Fletching"


partId : Part -> String
partId =
    partLabel >> String.toLower


{-| One kind of shaft, tip or fletching. `countsAs` has the ids of other types
that it is accepted for as well. Everything that uses a type has its own copy.
-}
type alias PartType =
    { id : String
    , name : String
    , countsAs : List String
    }


{-| The ids are stored, so they have to stay the same.
-}
builtIn : Part -> List PartType
builtIn part =
    List.map (\( id, name ) -> PartType id name []) <|
        case part of
            Shaft ->
                [ ( "wood", "Wood" )
                , ( "aluminum", "Aluminum" )
                , ( "carbonFiber", "Carbon fiber" )
                , ( "carbonComposite", "Carbon composite" )
                , ( "fiberglass", "Fiberglass" )
                ]

            Tip ->
                [ ( "fieldPoint", "Field point" )
                , ( "targetPoint", "Target point" )
                , ( "broadhead", "Broadhead" )
                , ( "blunt", "Blunt" )
                , ( "judo", "Judo" )
                ]

            Fletching ->
                [ ( "feather", "Feather" )
                , ( "fluFlu", "Flu-flu" )
                , ( "plasticVane", "Plastic vane" )
                , ( "aerovane", "Aerovane" )
                , ( "spinVane", "Spin vane" )
                , ( "bareShaft", "Bare shaft" )
                ]


customPrefix : String
customPrefix =
    "custom:"


{-| The name is what identifies a type of the user, so that the same type made
on two devices matches.
-}
custom : String -> List String -> PartType
custom name countsAs =
    { id = customPrefix ++ normalize name
    , name = name
    , countsAs = countsAs
    }


{-| Capitals and extra spaces do not make a name different.
-}
normalize : String -> String
normalize =
    String.words >> String.join " " >> String.toLower


{-| For a type that is not among the known ones, such as a deleted one.
-}
nameOfId : List PartType -> String -> String
nameOfId known id =
    List.filter (\partType -> partType.id == id) known
        |> List.head
        |> Maybe.map .name
        |> Maybe.withDefault
            (if String.startsWith customPrefix id then
                String.dropLeft (String.length customPrefix) id

             else
                id
            )


{-| Whether an arrow with the second type may be used where the first is
required.
-}
accepts : PartType -> PartType -> Bool
accepts required used =
    required.id == used.id || List.member required.id used.countsAs



-- The parts of an arrow


get : Part -> { a | shaft : b, tip : b, fletching : b } -> b
get part arrow =
    case part of
        Shaft ->
            arrow.shaft

        Tip ->
            arrow.tip

        Fletching ->
            arrow.fletching


set : Part -> b -> { a | shaft : b, tip : b, fletching : b } -> { a | shaft : b, tip : b, fletching : b }
set part value arrow =
    case part of
        Shaft ->
            { arrow | shaft = value }

        Tip ->
            { arrow | tip = value }

        Fletching ->
            { arrow | fletching = value }


mapPart : Part -> (b -> b) -> { a | shaft : Maybe b, tip : Maybe b, fletching : Maybe b } -> { a | shaft : Maybe b, tip : Maybe b, fletching : Maybe b }
mapPart part change arrow =
    set part (Maybe.map change (get part arrow)) arrow



-- The types that a round allows


allowed : Part -> { a | shafts : b, tips : b, fletchings : b } -> b
allowed part rules =
    case part of
        Shaft ->
            rules.shafts

        Tip ->
            rules.tips

        Fletching ->
            rules.fletchings


setAllowed : Part -> b -> { a | shafts : b, tips : b, fletchings : b } -> { a | shafts : b, tips : b, fletchings : b }
setAllowed part value rules =
    case part of
        Shaft ->
            { rules | shafts = value }

        Tip ->
            { rules | tips = value }

        Fletching ->
            { rules | fletchings = value }


mapAllowed : Part -> (b -> b) -> { a | shafts : List b, tips : List b, fletchings : List b } -> { a | shafts : List b, tips : List b, fletchings : List b }
mapAllowed part change rules =
    setAllowed part (List.map change (allowed part rules)) rules



-- Saving


encode : PartType -> Encode.Value
encode { id, name, countsAs } =
    if String.startsWith customPrefix id then
        Encode.object
            [ ( "name", Encode.string name )
            , ( "countsAs", Encode.list Encode.string countsAs )
            ]

    else
        Encode.string id


decoder : Part -> Decoder PartType
decoder part =
    typeDecoder (partId part) (builtIn part)


{-| One of the known types, or one of the user.
-}
typeDecoder : String -> List PartType -> Decoder PartType
typeDecoder what known =
    let
        isKnown id =
            List.any (\partType -> partType.id == id) known

        builtInDecoder =
            Decode.string
                |> Decode.andThen
                    (\id ->
                        case List.filter (\partType -> partType.id == id) known of
                            partType :: _ ->
                                Decode.succeed partType

                            [] ->
                                Decode.fail ("Unknown " ++ what ++ " " ++ id)
                    )

        customDecoder =
            Decode.map2 custom
                (Decode.field "name" Decode.string)
                (Decode.field "countsAs" (Decode.list Decode.string))
                |> Decode.andThen
                    (\partType ->
                        if normalize partType.name /= "" && List.all (\id -> isKnown id || String.startsWith customPrefix id) partType.countsAs then
                            Decode.succeed partType

                        else
                            Decode.fail ("Unexpected " ++ what)
                    )
    in
    Decode.oneOf [ builtInDecoder, customDecoder ]


partDecoder : Decoder Part
partDecoder =
    Decode.string
        |> Decode.andThen
            (\id ->
                case List.filter (\part -> partId part == id) parts of
                    part :: _ ->
                        Decode.succeed part

                    [] ->
                        Decode.fail ("Unknown part " ++ id)
            )
