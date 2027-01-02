module ArrowRules exposing (ArrowRules, any, decoder, describe, encode, problems)

{-| Which arrows may be used in a prescribed round.
-}

import ArrowPart exposing (Fletching, Part, Shaft, Tip)
import ArrowType exposing (ArrowType)
import Decoding
import Json.Decode as Decode exposing (Decoder)
import Json.Encode as Encode


{-| Arrows have to meet all of the criteria. A diameter that is exactly the
limit is allowed. An empty list allows everything, otherwise the arrow has to
have one of the values in it. With `sameAllRound` the arrows cannot be changed
after the first end.
-}
type alias ArrowRules =
    { minDiameter : Maybe Float
    , maxDiameter : Maybe Float
    , shafts : List Shaft
    , tips : List Tip
    , fletchings : List Fletching
    , sameAllRound : Bool
    }


any : ArrowRules
any =
    { minDiameter = Nothing
    , maxDiameter = Nothing
    , shafts = []
    , tips = []
    , fletchings = []
    , sameAllRound = False
    }


{-| Why the arrow is not allowed, or nothing if it is. An arrow for which a part
is not filled in does not meet a criterion for that part.
-}
problems : ArrowRules -> ArrowType -> List String
problems rules arrow =
    let
        beyond compare limit =
            Maybe.withDefault False (Maybe.map (compare arrow.diameter) limit)

        wrongPart part allowed value =
            case value of
                Just known ->
                    if List.isEmpty allowed || List.member known allowed then
                        []

                    else
                        [ String.toLower (ArrowPart.nameOf part known) ++ " is not allowed" ]

                Nothing ->
                    if List.isEmpty allowed then
                        []

                    else
                        [ String.toLower part.label ++ " not filled in" ]
    in
    List.concat
        [ if beyond (<) rules.minDiameter then
            [ "too thin" ]

          else
            []
        , if beyond (>) rules.maxDiameter then
            [ "too thick" ]

          else
            []
        , wrongPart ArrowPart.shaft rules.shafts arrow.shaft
        , wrongPart ArrowPart.tip rules.tips arrow.tip
        , wrongPart ArrowPart.fletching rules.fletchings arrow.fletching
        ]


{-| The criteria in words, empty if there are none.
-}
describe : ArrowRules -> List String
describe rules =
    let
        mm diameter =
            String.fromFloat diameter ++ " mm"

        diameters =
            case ( rules.minDiameter, rules.maxDiameter ) of
                ( Just least, Just most ) ->
                    if least == most then
                        [ "arrows of " ++ mm least ]

                    else
                        [ "arrows from " ++ String.fromFloat least ++ " to " ++ mm most ]

                ( Just least, Nothing ) ->
                    [ "arrows of at least " ++ mm least ]

                ( Nothing, Just most ) ->
                    [ "arrows up to " ++ mm most ]

                ( Nothing, Nothing ) ->
                    []

        oneOf part allowed =
            if List.isEmpty allowed then
                []

            else
                [ String.toLower part.label ++ ": " ++ String.toLower (String.join " or " (List.map (ArrowPart.nameOf part) allowed)) ]
    in
    diameters
        ++ oneOf ArrowPart.shaft rules.shafts
        ++ oneOf ArrowPart.tip rules.tips
        ++ oneOf ArrowPart.fletching rules.fletchings


encode : ArrowRules -> Encode.Value
encode rules =
    let
        limit =
            Maybe.map Encode.float >> Maybe.withDefault Encode.null
    in
    Encode.object
        [ ( "minDiameter", limit rules.minDiameter )
        , ( "maxDiameter", limit rules.maxDiameter )
        , ( "shafts", Encode.list (ArrowPart.encode ArrowPart.shaft) rules.shafts )
        , ( "tips", Encode.list (ArrowPart.encode ArrowPart.tip) rules.tips )
        , ( "fletchings", Encode.list (ArrowPart.encode ArrowPart.fletching) rules.fletchings )
        , ( "sameAllRound", Encode.bool rules.sameAllRound )
        ]


decoder : Decoder ArrowRules
decoder =
    Decode.map6 ArrowRules
        (Decode.field "minDiameter" (Decode.nullable Decode.float))
        (Decode.field "maxDiameter" (Decode.nullable Decode.float))
        (allowedDecoder "shafts" ArrowPart.shaft)
        (allowedDecoder "tips" ArrowPart.tip)
        (allowedDecoder "fletchings" ArrowPart.fletching)
        (Decode.field "sameAllRound" Decode.bool)


allowedDecoder : String -> Part a -> Decoder (List a)
allowedDecoder name part =
    Decoding.optional name (Decode.list (ArrowPart.decoder part)) []
