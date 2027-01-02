module Scorecard exposing (End, Entry, Scorecard, addEnd, arrowCount, arrows, decoder, encode, encodePlaced, encodeRules, endFromShots, endTotal, entriesDecoder, fromEnds, mapArrows, mapSingles, placed, placedDecoder, rulesDecoder, total, useForAll, withRules, xCount)

{-| The finished ends of a round, and how they are stored.
-}

import ArrowType exposing (ArrowType, Placed)
import Decoding
import Dict exposing (Dict)
import Distance exposing (Distance)
import Json.Decode as Decode exposing (Decoder)
import Json.Encode as Encode
import SingleArrow exposing (Tag)
import Target exposing (Face(..), Rules)
import Types exposing (ArrowSpec, FloatPosition, Score)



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
    , arrow : ArrowType
    , single : Maybe Tag
    }


endFromShots : Rules -> List { shot | arrow : ArrowSpec, score : Score, arrowType : ArrowType, single : Maybe Tag } -> End
endFromShots rules shots =
    End rules (List.map (\shot -> Entry shot.score (Just shot.arrow.pos) shot.arrowType shot.single) shots)


addEnd : End -> Scorecard -> Scorecard
addEnd end scorecard =
    Dict.insert (Dict.size scorecard + 1) end scorecard


fromEnds : List End -> Scorecard
fromEnds =
    List.foldl addEnd Dict.empty


{-| The same arrows as if they were of this type, with these numbered ones. Scores
without a position stay.
-}
useForAll : List Tag -> ArrowType -> Scorecard -> Scorecard
useForAll tags arrow =
    let
        change rules entry single =
            rescore rules { entry | arrow = arrow, single = single }
    in
    Dict.map (\_ end -> { end | entries = List.map2 (change end.rules) end.entries (SingleArrow.assign tags (List.map .single end.entries)) })


rescore : Rules -> Entry -> Entry
rescore rules entry =
    case entry.pos of
        Just pos ->
            { entry | score = (Target.scoreArrow rules (Target.place rules pos entry.arrow)).score }

        Nothing ->
            entry


{-| The same arrows, scored by other rules.
-}
withRules : Rules -> End -> End
withRules rules end =
    End rules (List.map (rescore rules) end.entries)


{-| For changes that make no difference to the scores.
-}
mapArrows : (ArrowType -> ArrowType) -> Scorecard -> Scorecard
mapArrows change =
    Dict.map (\_ end -> { end | entries = List.map (\entry -> { entry | arrow = change entry.arrow }) end.entries })


mapSingles : (Tag -> Tag) -> Scorecard -> Scorecard
mapSingles change =
    Dict.map (\_ end -> { end | entries = List.map (\entry -> { entry | single = Maybe.map change entry.single }) end.entries })


{-| The type of every arrow, in the order they were shot.
-}
arrows : Scorecard -> List ArrowType
arrows scorecard =
    List.concatMap (.entries >> List.map .arrow) (Dict.values scorecard)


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
placed : End -> Maybe (List Placed)
placed end =
    List.foldr (\entry rest -> Maybe.map2 (::) (Maybe.map (\pos -> Placed pos entry.arrow entry.single) entry.pos) rest) (Just []) end.entries



-- Saving


{-| How the type of an arrow is stored is up to the round.
-}
encode : (ArrowType -> List ( String, Encode.Value )) -> Scorecard -> Encode.Value
encode encodeArrow scorecard =
    Encode.list (encodeEnd encodeArrow) (Dict.values scorecard)


encodeEnd : (ArrowType -> List ( String, Encode.Value )) -> End -> Encode.Value
encodeEnd encodeArrow end =
    Encode.object
        (encodeRules end.rules ++ [ ( "shots", Encode.list (encodeEntry encodeArrow) end.entries ) ])


encodeRules : Rules -> List ( String, Encode.Value )
encodeRules rules =
    [ ( "target", Encode.string (faceId rules.face) )
    , ( "innerX", Encode.bool rules.innerX )
    , ( "distance", Maybe.withDefault Encode.null (Maybe.map Distance.encode rules.distance) )
    , ( "size", Maybe.withDefault Encode.null (Maybe.map Encode.float rules.size) )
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


encodeEntry : (ArrowType -> List ( String, Encode.Value )) -> Entry -> Encode.Value
encodeEntry encodeArrow { score, pos, arrow, single } =
    Encode.object
        ([ ( "label", Encode.string score.label )
         , ( "value", Encode.int score.value )
         ]
            ++ Maybe.withDefault [] (Maybe.map encodePosition pos)
            ++ encodeArrow arrow
            ++ SingleArrow.encodeTag single
        )


encodePlaced : (ArrowType -> List ( String, Encode.Value )) -> List Placed -> Encode.Value
encodePlaced encodeArrow =
    Encode.list (\{ pos, arrow, single } -> Encode.object (encodePosition pos ++ encodeArrow arrow ++ SingleArrow.encodeTag single))


encodePosition : FloatPosition -> List ( String, Encode.Value )
encodePosition pos =
    [ ( "x", Encode.float pos.x )
    , ( "y", Encode.float pos.y )
    ]


decoder : Decoder ArrowType -> Decoder Scorecard
decoder arrowDecoder =
    Decode.map fromEnds (Decode.list (endDecoder arrowDecoder))


endDecoder : Decoder ArrowType -> Decoder End
endDecoder arrowDecoder =
    Decode.map2 End rulesDecoder (Decode.field "shots" (entriesDecoder arrowDecoder))


rulesDecoder : Decoder Rules
rulesDecoder =
    Decode.map4 Rules
        (Decode.field "target" faceDecoder)
        (Decode.field "innerX" Decode.bool)
        distanceDecoder
        (Decoding.optional "size" (Decode.nullable sizeDecoder) Nothing)


{-| Earlier versions did not have it.
-}
distanceDecoder : Decoder (Maybe Distance)
distanceDecoder =
    Decoding.optional "distance" (Decode.nullable Distance.decoder) Nothing


sizeDecoder : Decoder Float
sizeDecoder =
    Decode.float
        |> Decode.andThen
            (\size ->
                if Target.isPossibleSize size then
                    Decode.succeed size

                else
                    Decode.fail "Unexpected size"
            )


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


entriesDecoder : Decoder ArrowType -> Decoder (List Entry)
entriesDecoder arrowDecoder =
    Decode.list (entryDecoder arrowDecoder)


entryDecoder : Decoder ArrowType -> Decoder Entry
entryDecoder arrowDecoder =
    Decode.map4 Entry
        (Decode.map2 Score
            (Decode.field "label" Decode.string)
            (Decode.field "value" Decode.int)
        )
        (Decode.maybe positionDecoder)
        arrowDecoder
        SingleArrow.tagDecoder


placedDecoder : Decoder ArrowType -> Decoder (List Placed)
placedDecoder arrowDecoder =
    Decode.list (Decode.map3 Placed positionDecoder arrowDecoder SingleArrow.tagDecoder)


positionDecoder : Decoder FloatPosition
positionDecoder =
    Decode.map2 FloatPosition
        (Decode.field "x" Decode.float)
        (Decode.field "y" Decode.float)
