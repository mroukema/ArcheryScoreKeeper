module Rounds exposing (Merged, Problem(..), Record, Rounds, decode, encode, fromLegacy, merge, new, newestFirst)

{-| All the rounds that were shot, and how they are stored in the browser and in
exported files. Both have the same format.
-}

import Dict exposing (Dict)
import Json.Decode as Decode exposing (Decoder)
import Json.Encode as Encode
import Scorecard exposing (Scorecard)
import Target exposing (Round)
import Time exposing (Posix)
import Types exposing (FloatPosition)



-- Model


{-| Rounds by id.
-}
type alias Rounds =
    Dict String Record


{-| `currentEnd` is the arrows placed since the last saved end. Rounds from
before the app kept the date have no `started`. `updated` tells which copy of a
round is the latest when importing.
-}
type alias Record =
    { id : String
    , started : Maybe Posix
    , updated : Posix
    , finished : Bool
    , round : Round
    , scorecard : Scorecard
    , currentEnd : List FloatPosition
    }


new : Posix -> Round -> Record
new now round =
    { id = String.fromInt (Time.posixToMillis now)
    , started = Just now
    , updated = now
    , finished = False
    , round = round
    , scorecard = Dict.empty
    , currentEnd = []
    }


{-| The round that an earlier version of the app stored, if anything was shot.
-}
fromLegacy : Posix -> String -> Maybe Record
fromLegacy now json =
    case Decode.decodeString Scorecard.legacyDecoder json of
        Ok { round, scorecard, currentEnd } ->
            if Dict.isEmpty scorecard && List.isEmpty currentEnd then
                Nothing

            else
                Just
                    { id = "earlier-" ++ String.fromInt (Time.posixToMillis now)
                    , started = Nothing
                    , updated = now
                    , finished = False
                    , round = round
                    , scorecard = scorecard
                    , currentEnd = currentEnd
                    }

        Err _ ->
            Nothing


newestFirst : Rounds -> List Record
newestFirst rounds =
    Dict.values rounds
        |> List.sortBy (\{ started } -> negate (Maybe.withDefault 0 (Maybe.map Time.posixToMillis started)))



-- Importing


type alias Merged =
    { rounds : Rounds
    , added : Int
    , updated : Int
    , unchanged : Int
    }


{-| Add rounds to the ones already here. Of a round that is in both, the one
changed last is kept. Nothing is ever removed.
-}
merge : Rounds -> Rounds -> Merged
merge incoming existing =
    let
        add id record merged =
            case Dict.get id merged.rounds of
                Nothing ->
                    { merged | rounds = Dict.insert id record merged.rounds, added = merged.added + 1 }

                Just current ->
                    if Time.posixToMillis record.updated > Time.posixToMillis current.updated then
                        { merged | rounds = Dict.insert id record merged.rounds, updated = merged.updated + 1 }

                    else
                        { merged | unchanged = merged.unchanged + 1 }
    in
    Dict.foldl add (Merged existing 0 0 0) incoming



-- Saving


{-| To be raised when older versions of the app can no longer read the rounds.
-}
formatVersion : Int
formatVersion =
    1


appName : String
appName =
    "ArcheryScoreKeeper"


encode : Rounds -> String
encode rounds =
    Encode.encode 0 <|
        Encode.object
            [ ( "app", Encode.string appName )
            , ( "version", Encode.int formatVersion )
            , ( "rounds", Encode.list encodeRecord (Dict.values rounds) )
            ]


encodeRecord : Record -> Encode.Value
encodeRecord record =
    Encode.object
        [ ( "id", Encode.string record.id )
        , ( "started", Maybe.withDefault Encode.null (Maybe.map encodeTime record.started) )
        , ( "updated", encodeTime record.updated )
        , ( "finished", Encode.bool record.finished )
        , ( "target", Encode.string (Scorecard.faceName record.round.face) )
        , ( "innerX", Encode.bool record.round.innerX )
        , ( "arrows", Encode.int record.round.arrows )
        , ( "ends", Scorecard.encode record.scorecard )
        , ( "currentEnd", Encode.list (Encode.object << Scorecard.encodePosition) record.currentEnd )
        ]


encodeTime : Posix -> Encode.Value
encodeTime =
    Encode.int << Time.posixToMillis


type Problem
    = NewerVersion
    | Unreadable


{-| One bad round makes everything unreadable, rather than losing it unnoticed.
-}
decode : String -> Result Problem Rounds
decode json =
    case Decode.decodeString versionDecoder json of
        Ok version ->
            if version > formatVersion then
                Err NewerVersion

            else
                Decode.decodeString (Decode.field "rounds" (Decode.list recordDecoder)) json
                    |> Result.map (List.map (\record -> ( record.id, record )) >> Dict.fromList)
                    |> Result.mapError (\_ -> Unreadable)

        Err _ ->
            Err Unreadable


versionDecoder : Decoder Int
versionDecoder =
    Decode.field "app" Decode.string
        |> Decode.andThen
            (\name ->
                if name == appName then
                    Decode.field "version" Decode.int

                else
                    Decode.fail "From another app"
            )


recordDecoder : Decoder Record
recordDecoder =
    Decode.map7 Record
        (Decode.field "id" idDecoder)
        (Decode.field "started" (Decode.nullable timeDecoder))
        (Decode.field "updated" timeDecoder)
        (Decode.field "finished" Decode.bool)
        roundDecoder
        (Decode.field "ends" Scorecard.decoder)
        (Decode.field "currentEnd" (Decode.list Scorecard.positionDecoder))


roundDecoder : Decoder Round
roundDecoder =
    Decode.map3 Round
        (Decode.field "target" Scorecard.faceDecoder)
        (Decode.field "innerX" Decode.bool)
        (Decode.field "arrows" Scorecard.arrowsDecoder)


timeDecoder : Decoder Posix
timeDecoder =
    Decode.map Time.millisToPosix Decode.int


{-| Ids are part of the page address, so only allow what is safe there.
-}
idDecoder : Decoder String
idDecoder =
    Decode.string
        |> Decode.andThen
            (\id ->
                if id /= "" && String.all (\char -> Char.isAlphaNum char || char == '-') id then
                    Decode.succeed id

                else
                    Decode.fail ("Unexpected id " ++ id)
            )
