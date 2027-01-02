module Arrow.Single exposing (SingleArrow, Tag, assign, decoder, encode, encodeTag, inOrder, labelProblem, plain, tagDecoder, unused)

{-| One arrow of a type, for shooters who number their arrows to compare them.
-}

import Arrow.Color as ArrowColor exposing (ArrowColor)
import Arrow.Weight as Weight exposing (Weight)
import Decoding
import Json.Decode as Decode exposing (Decoder)
import Json.Encode as Encode


{-| The label is what is written on the arrow, and the weight what it was measured to
be. Arrows that are lost or broken are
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



-- Saving


encode : SingleArrow -> List ( String, Encode.Value )
encode single =
    [ ( "label", Encode.string single.label )
    , ( "weight", Maybe.withDefault Encode.null (Maybe.map Weight.encode single.weight) )
    , ( "notes", Encode.string single.notes )
    , ( "inUse", Encode.bool single.inUse )
    , ( "color", Maybe.withDefault Encode.null (Maybe.map ArrowColor.encode single.color) )
    ]


decoder : Decoder SingleArrow
decoder =
    Decode.map5 SingleArrow
        (Decode.field "label" labelDecoder)
        (Decode.field "weight" (Decode.nullable (Weight.decoder Weight.WholeArrow)))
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
