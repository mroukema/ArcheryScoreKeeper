module Round.Scorecard exposing (End, Entry, Scorecard, addEnd, arrowCount, arrows, bows, decoder, encode, encodeNote, encodePlaced, encodeRules, endFromShots, endTotal, entriesDecoder, fromEnds, mapArrows, mapBows, mapSingles, noteDecoder, placed, placedDecoder, rulesDecoder, total, useForAll, withRules, xCount)

{-| The finished ends of a round, and how they are stored.
-}

import Arrow.Single as SingleArrow exposing (Tag)
import Arrow.Type exposing (ArrowType, Placed)
import Bow
import Decoding
import Dict exposing (Dict)
import Distance exposing (Distance)
import Json.Decode as Decode exposing (Decoder)
import Json.Encode as Encode
import Target exposing (Face(..), Rules)
import Target.Types exposing (ArrowSpec, FloatPosition, Score)



-- Model


{-| Ends by number, starting at 1.
-}
type alias Scorecard =
    Dict Int End


{-| Every end has its own rules and bow, since a free shoot can mix them. The note can be
empty. See `Round.Note` for what it can have.
-}
type alias End =
    { rules : Rules
    , bow : Maybe Bow.Shot
    , entries : List Entry
    , note : String
    }


{-| Ends saved by the first version of the app have no positions.
-}
type alias Entry =
    { score : Score
    , pos : Maybe FloatPosition
    , arrow : ArrowType
    , single : Maybe Tag
    }


endFromShots : Rules -> Maybe Bow.Shot -> String -> List { shot | arrow : ArrowSpec, score : Score, arrowType : ArrowType, single : Maybe Tag } -> End
endFromShots rules bow note shots =
    End rules bow (List.map (\shot -> Entry shot.score (Just shot.arrow.pos) shot.arrowType shot.single) shots) (String.trim note)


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
    { end | rules = rules, entries = List.map (rescore rules) end.entries }


{-| For changes that make no difference to the scores.
-}
mapArrows : (ArrowType -> ArrowType) -> Scorecard -> Scorecard
mapArrows change =
    Dict.map (\_ end -> { end | entries = List.map (\entry -> { entry | arrow = change entry.arrow }) end.entries })


mapSingles : (Tag -> Tag) -> Scorecard -> Scorecard
mapSingles change =
    Dict.map (\_ end -> { end | entries = List.map (\entry -> { entry | single = Maybe.map change entry.single }) end.entries })


mapBows : (Maybe Bow.Shot -> Maybe Bow.Shot) -> Scorecard -> Scorecard
mapBows change =
    Dict.map (\_ end -> { end | bow = change end.bow })


{-| The bow of every end.
-}
bows : Scorecard -> List (Maybe Bow.Shot)
bows scorecard =
    List.map .bow (Dict.values scorecard)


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


{-| How bows and types of arrows are stored is up to the round.
-}
encode : (Maybe Bow.Shot -> List ( String, Encode.Value )) -> (ArrowType -> List ( String, Encode.Value )) -> Scorecard -> Encode.Value
encode encodeBow encodeArrow scorecard =
    Encode.list (encodeEnd encodeBow encodeArrow) (Dict.values scorecard)


encodeEnd : (Maybe Bow.Shot -> List ( String, Encode.Value )) -> (ArrowType -> List ( String, Encode.Value )) -> End -> Encode.Value
encodeEnd encodeBow encodeArrow end =
    Encode.object
        (encodeRules end.rules ++ encodeBow end.bow ++ [ ( "shots", Encode.list (encodeEntry encodeArrow) end.entries ) ] ++ encodeNote end.note)


{-| Most ends have none.
-}
encodeNote : String -> List ( String, Encode.Value )
encodeNote note =
    if note == "" then
        []

    else
        [ ( "note", Encode.string note ) ]


noteDecoder : Decoder String
noteDecoder =
    Decoding.optional "note" Decode.string ""


encodeRules : Rules -> List ( String, Encode.Value )
encodeRules rules =
    [ ( "target", Encode.string (faceId rules.face) )
    , ( "innerX", Encode.bool rules.innerX )
    , ( "distance", Maybe.withDefault Encode.null (Maybe.map Distance.encode rules.distance) )
    , ( "size", Maybe.withDefault Encode.null (Maybe.map Encode.float rules.size) )
    ]
        ++ (if rules.linesDown then
                [ ( "linesDown", Encode.bool True ) ]

            else
                []
           )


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


decoder : Decoder (Maybe Bow.Shot) -> Decoder ArrowType -> Decoder Scorecard
decoder bowDecoder arrowDecoder =
    Decode.map fromEnds (Decode.list (endDecoder bowDecoder arrowDecoder))


endDecoder : Decoder (Maybe Bow.Shot) -> Decoder ArrowType -> Decoder End
endDecoder bowDecoder arrowDecoder =
    Decode.map4 End rulesDecoder bowDecoder (Decode.field "shots" (entriesDecoder arrowDecoder)) noteDecoder


rulesDecoder : Decoder Rules
rulesDecoder =
    Decode.map5 Rules
        (Decode.field "target" faceDecoder)
        (Decode.field "innerX" Decode.bool)
        (Decoding.optional "linesDown" Decode.bool False)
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
