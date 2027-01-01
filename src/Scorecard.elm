module Scorecard exposing (End, Entry, Legacy, Scorecard, addEnd, arrowCount, arrowsDecoder, decoder, encode, encodePosition, endFromShots, endTotal, faceDecoder, faceName, legacyDecoder, positionDecoder, positions, total, xCount)

{-| The finished ends of a round, and how they are stored.
-}

import Dict exposing (Dict)
import Json.Decode as Decode exposing (Decoder)
import Json.Encode as Encode
import Target exposing (Face(..), Round)
import Types exposing (FloatPosition, Score, Shot)



-- Model


{-| Ends by number, starting at 1.
-}
type alias Scorecard =
    Dict Int End


type alias End =
    List Entry


{-| Ends saved by the first version of the app have no positions.
-}
type alias Entry =
    { score : Score
    , pos : Maybe FloatPosition
    }


endFromShots : List Shot -> End
endFromShots shots =
    List.map (\shot -> Entry shot.score (Just shot.arrow.pos)) shots


addEnd : End -> Scorecard -> Scorecard
addEnd end scorecard =
    Dict.insert (Dict.size scorecard + 1) end scorecard


endTotal : End -> Int
endTotal end =
    List.sum (List.map (.score >> .value) end)


total : Scorecard -> Int
total scorecard =
    List.sum (List.map endTotal (Dict.values scorecard))


{-| How many arrows scored an X, for breaking ties.
-}
xCount : Scorecard -> Int
xCount scorecard =
    List.concat (Dict.values scorecard)
        |> List.filter (\entry -> entry.score.label == "X")
        |> List.length


arrowCount : Scorecard -> Int
arrowCount scorecard =
    List.sum (List.map List.length (Dict.values scorecard))


{-| Where every arrow landed, or Nothing if that is not known for all of them.
-}
positions : End -> Maybe (List FloatPosition)
positions end =
    List.foldr (\entry rest -> Maybe.map2 (::) entry.pos rest) (Just []) end



-- Saving


encode : Scorecard -> Encode.Value
encode scorecard =
    Encode.list (Encode.list encodeEntry) (Dict.values scorecard)


faceName : Face -> String
faceName face =
    case face of
        TenRing ->
            "tenRing"

        Field ->
            "field"


encodeEntry : Entry -> Encode.Value
encodeEntry { score, pos } =
    Encode.object
        ([ ( "label", Encode.string score.label )
         , ( "value", Encode.int score.value )
         ]
            ++ (Maybe.withDefault [] <| Maybe.map encodePosition pos)
        )


encodePosition : FloatPosition -> List ( String, Encode.Value )
encodePosition pos =
    [ ( "x", Encode.float pos.x )
    , ( "y", Encode.float pos.y )
    ]


{-| What earlier versions of the app stored: a single round. `currentEnd` is the
arrows placed so far.
-}
type alias Legacy =
    { round : Round
    , scorecard : Scorecard
    , currentEnd : List FloatPosition
    }


{-| The first version of the app stored only the list of ends. Before the field
target was added there was no round.
-}
legacyDecoder : Decoder Legacy
legacyDecoder =
    Decode.oneOf
        [ Decode.map3 Legacy
            legacyRoundDecoder
            (Decode.field "ends" decoder)
            (Decode.field "currentEnd" (Decode.list positionDecoder))
        , Decode.map (\scorecard -> Legacy Target.defaultRound scorecard []) decoder
        ]


legacyRoundDecoder : Decoder Round
legacyRoundDecoder =
    Decode.map3 Round
        (Decode.map (Maybe.withDefault Target.defaultRound.face)
            (Decode.maybe (Decode.field "target" faceDecoder))
        )
        (Decode.map (Maybe.withDefault Target.defaultRound.innerX)
            (Decode.maybe (Decode.field "innerX" Decode.bool))
        )
        (Decode.map (Maybe.withDefault Target.defaultRound.arrows)
            (Decode.maybe (Decode.field "arrows" arrowsDecoder))
        )


arrowsDecoder : Decoder Int
arrowsDecoder =
    Decode.int
        |> Decode.andThen
            (\arrows ->
                if List.member arrows Target.arrowChoices then
                    Decode.succeed arrows

                else
                    Decode.fail ("Unexpected number of arrows " ++ String.fromInt arrows)
            )


faceDecoder : Decoder Face
faceDecoder =
    Decode.string
        |> Decode.andThen
            (\name ->
                if name == faceName Field then
                    Decode.succeed Field

                else if name == faceName TenRing then
                    Decode.succeed TenRing

                else
                    Decode.fail ("Unknown target " ++ name)
            )


decoder : Decoder Scorecard
decoder =
    Decode.list (Decode.list entryDecoder)
        |> Decode.map (List.foldl addEnd Dict.empty)


entryDecoder : Decoder Entry
entryDecoder =
    Decode.map2 Entry
        (Decode.map2 Score
            (Decode.field "label" Decode.string)
            (Decode.field "value" Decode.int)
        )
        (Decode.maybe positionDecoder)


positionDecoder : Decoder FloatPosition
positionDecoder =
    Decode.map2 FloatPosition
        (Decode.field "x" Decode.float)
        (Decode.field "y" Decode.float)
