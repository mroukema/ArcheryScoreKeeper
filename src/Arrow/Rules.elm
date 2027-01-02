module Arrow.Rules exposing (ArrowRules, any, decoder, describe, encode, problems)

{-| Which arrows may be used in a prescribed round.
-}

import Arrow.Part as ArrowPart exposing (Part(..), PartType)
import Arrow.Type exposing (ArrowType)
import Decoding
import Json.Decode as Decode exposing (Decoder)
import Json.Encode as Encode


{-| Arrows have to meet all of the criteria. A diameter that is exactly the
limit is allowed. An empty list allows everything, otherwise the part of the
arrow has to be, or count as, one of the types in it. With `sameAllRound` the arrows cannot be changed
after the first end.
-}
type alias ArrowRules =
    { minDiameter : Maybe Float
    , maxDiameter : Maybe Float
    , shafts : List PartType
    , tips : List PartType
    , fletchings : List PartType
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

        wrongPart part =
            case ( ArrowPart.allowed part rules, ArrowPart.get part arrow ) of
                ( [], _ ) ->
                    []

                ( allowed, Just used ) ->
                    if List.any (\required -> ArrowPart.accepts required used) allowed then
                        []

                    else
                        [ String.toLower used.name ++ " is not allowed" ]

                ( _, Nothing ) ->
                    [ ArrowPart.partId part ++ " not filled in" ]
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
        , List.concatMap wrongPart ArrowPart.parts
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

        oneOf part =
            case ArrowPart.allowed part rules of
                [] ->
                    []

                allowed ->
                    [ ArrowPart.partId part ++ ": " ++ String.toLower (String.join " or " (List.map .name allowed)) ]
    in
    diameters ++ List.concatMap oneOf ArrowPart.parts


encode : ArrowRules -> Encode.Value
encode rules =
    let
        limit =
            Maybe.map Encode.float >> Maybe.withDefault Encode.null
    in
    Encode.object
        [ ( "minDiameter", limit rules.minDiameter )
        , ( "maxDiameter", limit rules.maxDiameter )
        , ( "shafts", Encode.list ArrowPart.encode rules.shafts )
        , ( "tips", Encode.list ArrowPart.encode rules.tips )
        , ( "fletchings", Encode.list ArrowPart.encode rules.fletchings )
        , ( "sameAllRound", Encode.bool rules.sameAllRound )
        ]


decoder : Decoder ArrowRules
decoder =
    Decode.map6 ArrowRules
        (Decode.field "minDiameter" (Decode.nullable Decode.float))
        (Decode.field "maxDiameter" (Decode.nullable Decode.float))
        (allowedDecoder "shafts" Shaft)
        (allowedDecoder "tips" Tip)
        (allowedDecoder "fletchings" Fletching)
        (Decode.field "sameAllRound" Decode.bool)


allowedDecoder : String -> Part -> Decoder (List PartType)
allowedDecoder name part =
    Decoding.optional name (Decode.list (ArrowPart.decoder part)) []
