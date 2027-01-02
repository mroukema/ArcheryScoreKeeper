module ArrowRules exposing (ArrowRules, allows, any, decoder, describe, encode)

{-| Which arrows may be used in a prescribed round.
-}

import ArrowType exposing (ArrowType)
import Json.Decode as Decode exposing (Decoder)
import Json.Encode as Encode


{-| Arrows have to meet all of the criteria. A diameter that is exactly the
limit is allowed. With `sameAllRound` the arrows cannot be changed after the
first end.

To add a criterion, such as the material of the shaft, add it here and to
`allows`, `describe`, `encode` and `decoder`.

-}
type alias ArrowRules =
    { minDiameter : Maybe Float
    , maxDiameter : Maybe Float
    , sameAllRound : Bool
    }


any : ArrowRules
any =
    { minDiameter = Nothing
    , maxDiameter = Nothing
    , sameAllRound = False
    }


allows : ArrowRules -> ArrowType -> Bool
allows rules arrow =
    let
        meets compare limit =
            Maybe.withDefault True (Maybe.map (compare arrow.diameter) limit)
    in
    meets (>=) rules.minDiameter && meets (<=) rules.maxDiameter


{-| The criteria in words, or Nothing if there are none.
-}
describe : ArrowRules -> Maybe String
describe rules =
    let
        mm diameter =
            String.fromFloat diameter ++ " mm"
    in
    case ( rules.minDiameter, rules.maxDiameter ) of
        ( Just least, Just most ) ->
            if least == most then
                Just ("arrows of " ++ mm least)

            else
                Just ("arrows from " ++ String.fromFloat least ++ " to " ++ mm most)

        ( Just least, Nothing ) ->
            Just ("arrows of at least " ++ mm least)

        ( Nothing, Just most ) ->
            Just ("arrows up to " ++ mm most)

        ( Nothing, Nothing ) ->
            Nothing


encode : ArrowRules -> Encode.Value
encode rules =
    let
        limit =
            Maybe.map Encode.float >> Maybe.withDefault Encode.null
    in
    Encode.object
        [ ( "minDiameter", limit rules.minDiameter )
        , ( "maxDiameter", limit rules.maxDiameter )
        , ( "sameAllRound", Encode.bool rules.sameAllRound )
        ]


decoder : Decoder ArrowRules
decoder =
    Decode.map3 ArrowRules
        (Decode.field "minDiameter" (Decode.nullable Decode.float))
        (Decode.field "maxDiameter" (Decode.nullable Decode.float))
        (Decode.field "sameAllRound" Decode.bool)
