module Bow exposing (Bow, Measure, Quantity(..), Shot, Unit(..), builtInCategories, decoder, describe, earlierPresets, encode, encodeMeasure, encodeShot, measureDecoder, measureToString, parseMeasure, shotDecoder, toFullString, toPounds, toShot, toString, unitName, units)

{-| The bows of the shooter.
-}

import Arrow.Part as ArrowPart exposing (PartType)
import Bow.Accessory as Accessory
import Decoding
import Json.Decode as Decode exposing (Decoder)
import Json.Encode as Encode


{-| Only the name is required. `accessories` are the ids of those attached, and
`presets` of those that can be used. Ones that were deleted since are ignored.
-}
type alias Bow =
    { name : String
    , category : Maybe PartType
    , drawWeight : Maybe Measure
    , drawLength : Maybe Measure
    , length : Maybe Measure
    , braceHeight : Maybe Measure
    , notes : String
    , accessories : List String
    , presets : List String
    }


{-| What a round keeps of a bow. It stays as it was when the bow is changed
later, except for the name.
-}
type alias Shot =
    { id : String
    , name : String
    , category : Maybe PartType
    , drawWeight : Maybe Measure
    , braceHeight : Maybe Measure
    , accessories : List Accessory.Shot
    }


toShot : String -> List Accessory.Shot -> Bow -> Shot
toShot id accessories { name, category, drawWeight, braceHeight } =
    Shot id name category drawWeight braceHeight accessories


{-| The user can add more, in the same way as types of arrow parts. The ids are
stored, so they have to stay the same.
-}
builtInCategories : List PartType
builtInCategories =
    [ PartType "recurve" "Recurve" []
    , PartType "barebow" "Barebow" []
    , PartType "compound" "Compound" []
    , PartType "traditional" "Traditional" []
    , PartType "longbow" "Longbow" []
    , PartType "horsebow" "Horsebow" []
    ]


toString : Shot -> String
toString bow =
    String.join ", " (bow.name :: essentials bow)


{-| With how it was set up and what was attached to it.
-}
toFullString : Shot -> String
toFullString bow =
    toString bow
        ++ (case bow.braceHeight of
                Just height ->
                    ", brace height " ++ measureToString height

                Nothing ->
                    ""
           )
        ++ (if List.isEmpty bow.accessories then
                ""

            else
                ", with " ++ String.join ", " (List.map .name bow.accessories)
           )


essentials : { a | category : Maybe PartType, drawWeight : Maybe Measure } -> List String
essentials { category, drawWeight } =
    List.filterMap identity
        [ Maybe.map (.name >> String.toLower) category
        , Maybe.map measureToString drawWeight
        ]


{-| Without the name and notes.
-}
describe : Bow -> String
describe bow =
    let
        detail name =
            Maybe.map (\measure -> name ++ " " ++ measureToString measure)
    in
    String.join ", " <|
        essentials bow
            ++ List.filterMap identity
                [ detail "draw length" bow.drawLength
                , detail "length" bow.length
                , detail "brace height" bow.braceHeight
                ]



-- Measures


type alias Measure =
    { amount : Float
    , unit : Unit
    }


type Unit
    = Pounds
    | Kilograms
    | Inches
    | Centimetres


type Quantity
    = DrawWeight
    | DrawLength
    | Length
    | BraceHeight


units : Quantity -> List Unit
units quantity =
    if quantity == DrawWeight then
        [ Pounds, Kilograms ]

    else
        [ Inches, Centimetres ]


unitName : Unit -> String
unitName unit =
    case unit of
        Pounds ->
            "lb"

        Kilograms ->
            "kg"

        Inches ->
            "in"

        Centimetres ->
            "cm"


measureToString : Measure -> String
measureToString { amount, unit } =
    String.fromFloat amount ++ " " ++ unitName unit


toPounds : Measure -> Float
toPounds { amount, unit } =
    if unit == Kilograms then
        amount * 2.20462

    else
        amount


{-| The least and most, about the same in both units.
-}
range : Quantity -> Unit -> ( Float, Float )
range quantity unit =
    case ( quantity, unit ) of
        ( DrawWeight, Kilograms ) ->
            ( 2, 70 )

        ( DrawWeight, _ ) ->
            ( 5, 150 )

        ( DrawLength, Centimetres ) ->
            ( 35, 102 )

        ( DrawLength, _ ) ->
            ( 14, 40 )

        ( BraceHeight, Centimetres ) ->
            ( 7, 31 )

        ( BraceHeight, _ ) ->
            ( 3, 12 )

        ( Length, Centimetres ) ->
            ( 50, 230 )

        ( Length, _ ) ->
            ( 20, 90 )


isPossible : Quantity -> Measure -> Bool
isPossible quantity { amount, unit } =
    let
        ( least, most ) =
            range quantity unit
    in
    List.member unit (units quantity) && amount >= least && amount <= most


{-| With a decimal point or comma. It can be left empty. The problem is what to
tell the user.
-}
parseMeasure : Quantity -> Unit -> String -> Result String (Maybe Measure)
parseMeasure quantity unit typed =
    let
        ( least, most ) =
            range quantity unit

        problem =
            Err ("A number from " ++ String.fromFloat least ++ " to " ++ measureToString (Measure most unit))
    in
    if String.trim typed == "" then
        Ok Nothing

    else
        case String.toFloat (String.replace "," "." (String.trim typed)) of
            Just number ->
                let
                    measure =
                        Measure (toFloat (round (number * 100)) / 100) unit
                in
                if isPossible quantity measure then
                    Ok (Just measure)

                else
                    problem

            Nothing ->
                problem



-- Saving


encode : Bow -> List ( String, Encode.Value )
encode bow =
    [ ( "name", Encode.string bow.name )
    , ( "category", orNull ArrowPart.encode bow.category )
    , ( "drawWeight", orNull encodeMeasure bow.drawWeight )
    , ( "drawLength", orNull encodeMeasure bow.drawLength )
    , ( "length", orNull encodeMeasure bow.length )
    , ( "braceHeight", orNull encodeMeasure bow.braceHeight )
    , ( "notes", Encode.string bow.notes )
    , ( "accessories", Encode.list Encode.string bow.accessories )
    , ( "presets", Encode.list Encode.string bow.presets )
    ]


encodeShot : Shot -> Encode.Value
encodeShot bow =
    Encode.object
        [ ( "id", Encode.string bow.id )
        , ( "name", Encode.string bow.name )
        , ( "category", orNull ArrowPart.encode bow.category )
        , ( "drawWeight", orNull encodeMeasure bow.drawWeight )
        , ( "braceHeight", orNull encodeMeasure bow.braceHeight )
        , ( "accessories", Encode.list Accessory.encodeShot bow.accessories )
        ]


orNull : (a -> Encode.Value) -> Maybe a -> Encode.Value
orNull encodeValue =
    Maybe.map encodeValue >> Maybe.withDefault Encode.null


encodeMeasure : Measure -> Encode.Value
encodeMeasure { amount, unit } =
    Encode.object
        [ ( "amount", Encode.float amount )
        , ( "unit", Encode.string (unitName unit) )
        ]


{-| The id is that of the bow.
-}
decoder : String -> Decoder Bow
decoder id =
    Decode.map8 Bow
        nameDecoder
        categoryDecoder
        (measureField "drawWeight" DrawWeight)
        (measureField "drawLength" DrawLength)
        (measureField "length" Length)
        (Decoding.optional "braceHeight" (Decode.nullable (measureDecoder BraceHeight)) Nothing)
        (Decode.field "notes" Decode.string)
        (Decoding.optional "accessories" (Decode.list Decode.string) [])
        |> Decode.map2 (|>) (Decoding.optional "presets" (presetIdsDecoder id) [])


{-| In version 11 every bow had its own presets.
-}
presetIdsDecoder : String -> Decoder (List String)
presetIdsDecoder id =
    Decode.oneOf
        [ Decode.list Decode.string
        , Decode.map (List.map Tuple.first) (earlierPresets id)
        ]


{-| The presets that are stored with the bow, with new ids. These are always the
same, so that importing them again does not add them again.
-}
earlierPresets : String -> Decoder (List ( String, Accessory.Preset ))
earlierPresets id =
    Decode.list Accessory.presetDecoder
        |> Decode.map (List.indexedMap (\index preset -> ( id ++ "-" ++ String.fromInt (index + 1), preset )))


shotDecoder : Decoder Shot
shotDecoder =
    Decode.map6 Shot
        (Decode.field "id" Decode.string)
        nameDecoder
        categoryDecoder
        (measureField "drawWeight" DrawWeight)
        (Decoding.optional "braceHeight" (Decode.nullable (measureDecoder BraceHeight)) Nothing)
        (Decoding.optional "accessories" (Decode.list Accessory.shotDecoder) [])


nameDecoder : Decoder String
nameDecoder =
    Decode.field "name" Decode.string
        |> Decode.andThen
            (\name ->
                if String.trim name == "" then
                    Decode.fail "A bow without a name"

                else
                    Decode.succeed name
            )


categoryDecoder : Decoder (Maybe PartType)
categoryDecoder =
    Decode.field "category" (Decode.nullable (ArrowPart.typeDecoder "bow category" builtInCategories))


measureField : String -> Quantity -> Decoder (Maybe Measure)
measureField name quantity =
    Decode.field name (Decode.nullable (measureDecoder quantity))


measureDecoder : Quantity -> Decoder Measure
measureDecoder quantity =
    Decode.map2 Tuple.pair
        (Decode.field "amount" Decode.float)
        (Decode.field "unit" Decode.string)
        |> Decode.andThen
            (\( amount, name ) ->
                case List.filter (\unit -> unitName unit == name) (units quantity) of
                    unit :: _ ->
                        if isPossible quantity (Measure amount unit) then
                            Decode.succeed (Measure amount unit)

                        else
                            Decode.fail "Unexpected amount"

                    [] ->
                        Decode.fail ("Unknown unit " ++ name)
            )
