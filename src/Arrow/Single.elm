module Arrow.Single exposing (SingleArrow, Tag, Weight, WeightUnit(..), assign, decoder, encode, encodeTag, inOrder, labelProblem, parseWeight, plain, tagDecoder, unitName, units, unused, weightToString)

{-| One arrow of a type, for shooters who number their arrows to compare them.
-}

import Arrow.Color as ArrowColor exposing (ArrowColor)
import Decoding
import Json.Decode as Decode exposing (Decoder)
import Json.Encode as Encode


{-| The label is what is written on the arrow. Arrows that are lost or broken are
not in use, but keep their results.
-}
type alias SingleArrow =
    { label : String
    , weight : Maybe Weight
    , notes : String
    , inUse : Bool
    , color : Maybe ArrowColor
    }


{-| What a shot knows of its arrow. The label and color are
copies.
-}
type alias Tag =
    { id : String
    , label : String
    , color : Maybe ArrowColor
    }


type alias Weight =
    { amount : Float
    , unit : WeightUnit
    }


type WeightUnit
    = Grains
    | Grams


plain : String -> SingleArrow
plain label =
    { label = label
    , weight = Nothing
    , notes = ""
    , inUse = True
    , color = Nothing
    }


{-| It has to fit next to an arrow on the target.
-}
labelProblem : String -> Maybe String
labelProblem label =
    if label == "" then
        Just "Give the arrow a number to save it."

    else if String.length label > 3 then
        Just "The number can have up to 3 characters."

    else
        Nothing


{-| Numbers by their value, and then the other labels.
-}
inOrder : (a -> String) -> List a -> List a
inOrder toLabel =
    List.sortBy
        (\item ->
            case String.toInt (toLabel item) of
                Just number ->
                    ( 0, number, "" )

                Nothing ->
                    ( 1, 0, String.toLower (toLabel item) )
        )



-- Which arrow is shot


{-| The arrows that are left, in order.
-}
unused : List Tag -> List (Maybe Tag) -> List Tag
unused tags used =
    let
        usedIds =
            List.filterMap (Maybe.map .id) used
    in
    List.filter (\tag -> not (List.member tag.id usedIds)) tags


{-| The arrows of an end as if they were from these. They keep their labels where
possible, and otherwise are taken in order.
-}
assign : List Tag -> List (Maybe Tag) -> List (Maybe Tag)
assign tags before =
    let
        step old done =
            let
                left =
                    unused tags done

                sameLabel =
                    List.filter (\tag -> Just tag.label == Maybe.map .label old) left
            in
            done ++ [ List.head (sameLabel ++ left) ]
    in
    List.foldl step [] before



-- Weight


units : List WeightUnit
units =
    [ Grains, Grams ]


unitName : WeightUnit -> String
unitName unit =
    case unit of
        Grains ->
            "gr"

        Grams ->
            "g"


weightToString : Weight -> String
weightToString { amount, unit } =
    String.fromFloat amount ++ " " ++ unitName unit


range : WeightUnit -> ( Float, Float )
range unit =
    case unit of
        Grains ->
            ( 50, 2000 )

        Grams ->
            ( 3, 130 )


isPossible : Weight -> Bool
isPossible { amount, unit } =
    amount >= Tuple.first (range unit) && amount <= Tuple.second (range unit)


{-| With a decimal point or comma. It can be left empty.
-}
parseWeight : WeightUnit -> String -> Result String (Maybe Weight)
parseWeight unit typed =
    if String.trim typed == "" then
        Ok Nothing

    else
        case String.toFloat (String.replace "," "." (String.trim typed)) of
            Just number ->
                let
                    weight =
                        Weight (toFloat (round (number * 100)) / 100) unit
                in
                if isPossible weight then
                    Ok (Just weight)

                else
                    Err
                        ("The weight has to be from "
                            ++ String.fromFloat (Tuple.first (range unit))
                            ++ " to "
                            ++ weightToString (Weight (Tuple.second (range unit)) unit)
                            ++ "."
                        )

            Nothing ->
                Err "Enter the weight as a number, or leave it empty."



-- Saving


encode : SingleArrow -> List ( String, Encode.Value )
encode single =
    [ ( "label", Encode.string single.label )
    , ( "weight"
      , case single.weight of
            Just { amount, unit } ->
                Encode.object [ ( "amount", Encode.float amount ), ( "unit", Encode.string (unitName unit) ) ]

            Nothing ->
                Encode.null
      )
    , ( "notes", Encode.string single.notes )
    , ( "inUse", Encode.bool single.inUse )
    , ( "color", Maybe.withDefault Encode.null (Maybe.map ArrowColor.encode single.color) )
    ]


decoder : Decoder SingleArrow
decoder =
    Decode.map5 SingleArrow
        (Decode.field "label" labelDecoder)
        (Decode.field "weight" (Decode.nullable weightDecoder))
        notesDecoder
        (Decode.field "inUse" Decode.bool)
        colorDecoder


{-| Before version 9 there was a description too. It is now the start of the notes.
-}
notesDecoder : Decoder String
notesDecoder =
    Decode.map2
        (\description notes -> String.join "\n" (List.filter ((/=) "") [ description, notes ]))
        (Decoding.optional "description" Decode.string "")
        (Decode.field "notes" Decode.string)


{-| Version 7 did not have it.
-}
colorDecoder : Decoder (Maybe ArrowColor)
colorDecoder =
    Decoding.optional "color" (Decode.nullable ArrowColor.decoder) Nothing


labelDecoder : Decoder String
labelDecoder =
    Decode.string
        |> Decode.andThen
            (\label ->
                case labelProblem label of
                    Just problem ->
                        Decode.fail problem

                    Nothing ->
                        Decode.succeed label
            )


weightDecoder : Decoder Weight
weightDecoder =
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
                if isPossible weight then
                    Decode.succeed weight

                else
                    Decode.fail "Unexpected weight"
            )


{-| Part of a shot, which most often has none.
-}
encodeTag : Maybe Tag -> List ( String, Encode.Value )
encodeTag maybeTag =
    case maybeTag of
        Just { id, label, color } ->
            [ ( "single"
              , Encode.object
                    ([ ( "id", Encode.string id ), ( "label", Encode.string label ) ]
                        ++ Maybe.withDefault [] (Maybe.map (\used -> [ ( "color", ArrowColor.encode used ) ]) color)
                    )
              )
            ]

        Nothing ->
            []


tagDecoder : Decoder (Maybe Tag)
tagDecoder =
    Decoding.optional "single"
        (Decode.map3 (\id label color -> Just (Tag id label color))
            (Decode.field "id" Decode.string)
            (Decode.field "label" labelDecoder)
            colorDecoder
        )
        Nothing
