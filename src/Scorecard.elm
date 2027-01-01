module Scorecard exposing (End, Entry, Saved, Scorecard, addEnd, decode, encode, endFromShots, endTotal, positions, total)

{-| The finished ends of a round, and how everything is stored in the browser.
-}

import Dict exposing (Dict)
import Json.Decode as Decode exposing (Decoder)
import Json.Encode as Encode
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


{-| Where every arrow landed, or Nothing if that is not known for all of them.
-}
positions : End -> Maybe (List FloatPosition)
positions end =
    List.foldr (\entry rest -> Maybe.map2 (::) entry.pos rest) (Just []) end



-- Saving


{-| What is kept between visits. `currentEnd` is the arrows placed so far.
-}
type alias Saved =
    { scorecard : Scorecard
    , currentEnd : List FloatPosition
    }


encode : Saved -> String
encode saved =
    Encode.encode 0 <|
        Encode.object
            [ ( "ends", Encode.list (Encode.list encodeEntry) (Dict.values saved.scorecard) )
            , ( "currentEnd", Encode.list (Encode.object << encodePosition) saved.currentEnd )
            ]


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


{-| Missing or unreadable data gives an empty scorecard.
-}
decode : Maybe String -> Saved
decode saved =
    saved
        |> Maybe.andThen (Decode.decodeString savedDecoder >> Result.toMaybe)
        |> Maybe.withDefault (Saved Dict.empty [])


{-| The first version of the app stored only the list of ends.
-}
savedDecoder : Decoder Saved
savedDecoder =
    Decode.oneOf
        [ Decode.map2 Saved
            (Decode.field "ends" scorecardDecoder)
            (Decode.field "currentEnd" (Decode.list positionDecoder))
        , Decode.map (\scorecard -> Saved scorecard []) scorecardDecoder
        ]


scorecardDecoder : Decoder Scorecard
scorecardDecoder =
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
