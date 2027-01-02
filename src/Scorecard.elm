module Scorecard exposing (End, Entry, Scorecard, addEnd, arrowCount, decoder, encode, encodePositions, encodeRules, endFromShots, endTotal, entriesDecoder, fromEnds, positions, positionsDecoder, rescore, rulesDecoder, total, xCount)

{-| The finished ends of a round, and how they are stored.
-}

import Decoding
import Dict exposing (Dict)
import Distance exposing (Distance)
import Json.Decode as Decode exposing (Decoder)
import Json.Encode as Encode
import Target exposing (Face(..), Rules)
import Types exposing (ArrowSpec, FloatPosition, Score, Shot)



-- Model


{-| Ends by number, starting at 1.
-}
type alias Scorecard =
    Dict Int End


{-| Every end has its own rules, since a free shoot can mix targets.
-}
type alias End =
    { rules : Rules
    , entries : List Entry
    }


{-| Ends saved by the first version of the app have no positions.
-}
type alias Entry =
    { score : Score
    , pos : Maybe FloatPosition
    }


endFromShots : Rules -> List Shot -> End
endFromShots rules shots =
    End rules (List.map (\shot -> Entry shot.score (Just shot.arrow.pos)) shots)


addEnd : End -> Scorecard -> Scorecard
addEnd end scorecard =
    Dict.insert (Dict.size scorecard + 1) end scorecard


fromEnds : List End -> Scorecard
fromEnds =
    List.foldl addEnd Dict.empty


{-| The same arrows, but thicker or thinner. Scores without a position stay.
-}
rescore : Float -> Scorecard -> Scorecard
rescore radius =
    let
        rescoreEntry rules entry =
            case entry.pos of
                Just pos ->
                    { entry | score = (Target.scoreArrow rules (ArrowSpec radius pos)).score }

                Nothing ->
                    entry
    in
    Dict.map (\_ end -> { end | entries = List.map (rescoreEntry end.rules) end.entries })


endTotal : End -> Int
endTotal end =
    List.sum (List.map (.score >> .value) end.entries)


total : Scorecard -> Int
total scorecard =
    List.sum (List.map endTotal (Dict.values scorecard))


{-| How many arrows scored an X, for breaking ties.
-}
xCount : Scorecard -> Int
xCount scorecard =
    List.concatMap .entries (Dict.values scorecard)
        |> List.filter (\entry -> entry.score.label == "X")
        |> List.length


arrowCount : Scorecard -> Int
arrowCount scorecard =
    List.sum (List.map (.entries >> List.length) (Dict.values scorecard))


{-| Where every arrow landed, or Nothing if that is not known for all of them.
-}
positions : End -> Maybe (List FloatPosition)
positions end =
    List.foldr (\entry rest -> Maybe.map2 (::) entry.pos rest) (Just []) end.entries



-- Saving


encode : Scorecard -> Encode.Value
encode scorecard =
    Encode.list encodeEnd (Dict.values scorecard)


encodeEnd : End -> Encode.Value
encodeEnd end =
    Encode.object
        (encodeRules end.rules ++ [ ( "shots", Encode.list encodeEntry end.entries ) ])


encodeRules : Rules -> List ( String, Encode.Value )
encodeRules rules =
    [ ( "target", Encode.string (faceId rules.face) )
    , ( "innerX", Encode.bool rules.innerX )
    , ( "distance", Maybe.withDefault Encode.null (Maybe.map Distance.encode rules.distance) )
    ]


faceId : Face -> String
faceId face =
    case face of
        TenRing ->
            "tenRing"

        Field ->
            "field"

        Bear ->
            "bear"

        Squirrel ->
            "squirrel"


encodeEntry : Entry -> Encode.Value
encodeEntry { score, pos } =
    Encode.object
        ([ ( "label", Encode.string score.label )
         , ( "value", Encode.int score.value )
         ]
            ++ (Maybe.withDefault [] <| Maybe.map encodePosition pos)
        )


encodePositions : List FloatPosition -> Encode.Value
encodePositions =
    Encode.list (encodePosition >> Encode.object)


encodePosition : FloatPosition -> List ( String, Encode.Value )
encodePosition pos =
    [ ( "x", Encode.float pos.x )
    , ( "y", Encode.float pos.y )
    ]


decoder : Decoder Scorecard
decoder =
    Decode.map fromEnds (Decode.list endDecoder)


endDecoder : Decoder End
endDecoder =
    Decode.map2 End rulesDecoder (Decode.field "shots" entriesDecoder)


rulesDecoder : Decoder Rules
rulesDecoder =
    Decode.map3 Rules
        (Decode.field "target" faceDecoder)
        (Decode.field "innerX" Decode.bool)
        distanceDecoder


{-| Earlier versions did not have it.
-}
distanceDecoder : Decoder (Maybe Distance)
distanceDecoder =
    Decoding.optional "distance" (Decode.nullable Distance.decoder) Nothing


faceDecoder : Decoder Face
faceDecoder =
    Decode.string
        |> Decode.andThen
            (\id ->
                case List.filter (\face -> faceId face == id) Target.faces of
                    face :: _ ->
                        Decode.succeed face

                    [] ->
                        Decode.fail ("Unknown target " ++ id)
            )


entriesDecoder : Decoder (List Entry)
entriesDecoder =
    Decode.list entryDecoder


entryDecoder : Decoder Entry
entryDecoder =
    Decode.map2 Entry
        (Decode.map2 Score
            (Decode.field "label" Decode.string)
            (Decode.field "value" Decode.int)
        )
        (Decode.maybe positionDecoder)


positionsDecoder : Decoder (List FloatPosition)
positionsDecoder =
    Decode.list positionDecoder


positionDecoder : Decoder FloatPosition
positionDecoder =
    Decode.map2 FloatPosition
        (Decode.field "x" Decode.float)
        (Decode.field "y" Decode.float)
