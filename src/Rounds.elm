module Rounds exposing (Counts, CustomFormat, Kind(..), Merged, Problem(..), Record, Store, decode, empty, encode, fromLegacy, isComplete, merge, new, newestFirst)

{-| Everything the app keeps: the rounds that were shot, and the prescribed
rounds the user made. The browser's storage and exported files have the same
format.
-}

import Dict exposing (Dict)
import Format exposing (Format)
import Json.Decode as Decode exposing (Decoder)
import Json.Encode as Encode
import Scorecard exposing (End, Scorecard)
import Target exposing (Rules)
import Time exposing (Posix)
import Types exposing (FloatPosition)



-- Model


{-| Both by id.
-}
type alias Store =
    { rounds : Dict String Record
    , formats : Dict String CustomFormat
    }


empty : Store
empty =
    Store Dict.empty Dict.empty


{-| `rules` and `currentEnd` are of the end being shot. Rounds from before the
app kept the date have no `started`. `updated` tells which copy of a round is
the latest when importing.
-}
type alias Record =
    { id : String
    , started : Maybe Posix
    , updated : Posix
    , finished : Bool
    , kind : Kind
    , scorecard : Scorecard
    , rules : Rules
    , currentEnd : List FloatPosition
    }


{-| A free shoot has any number of ends, of any number of arrows, on any target.
A prescribed round keeps its own copy of the format, so changing or deleting the
format later does not affect it.
-}
type Kind
    = Free
    | Prescribed Format


type alias CustomFormat =
    { id : String
    , updated : Posix
    , format : Format
    }


{-| The rules are for the first end of a free shoot.
-}
new : Posix -> Rules -> Kind -> Record
new now rules kind =
    { id = String.fromInt (Time.posixToMillis now)
    , started = Just now
    , updated = now
    , finished = False
    , kind = kind
    , scorecard = Dict.empty
    , rules =
        case kind of
            Free ->
                rules

            Prescribed format ->
                format.rules
    , currentEnd = []
    }


{-| Whether all ends of a prescribed round are shot.
-}
isComplete : Record -> Bool
isComplete record =
    case record.kind of
        Free ->
            False

        Prescribed format ->
            Dict.size record.scorecard >= format.ends


newestFirst : Store -> List Record
newestFirst store =
    Dict.values store.rounds
        |> List.sortBy (\{ started } -> negate (Maybe.withDefault 0 (Maybe.map Time.posixToMillis started)))



-- Importing


type alias Merged =
    { store : Store
    , rounds : Counts
    , formats : Counts
    }


type alias Counts =
    { added : Int
    , updated : Int
    , unchanged : Int
    }


{-| Add to what is already here. Of anything that is in both, the one changed
last is kept. Nothing is ever removed.
-}
merge : Store -> Store -> Merged
merge incoming existing =
    let
        ( rounds, roundCounts ) =
            mergeById incoming.rounds existing.rounds

        ( formats, formatCounts ) =
            mergeById incoming.formats existing.formats
    in
    Merged (Store rounds formats) roundCounts formatCounts


mergeById : Dict String { a | updated : Posix } -> Dict String { a | updated : Posix } -> ( Dict String { a | updated : Posix }, Counts )
mergeById incoming existing =
    let
        add id item ( merged, counts ) =
            case Dict.get id merged of
                Nothing ->
                    ( Dict.insert id item merged, { counts | added = counts.added + 1 } )

                Just current ->
                    if Time.posixToMillis item.updated > Time.posixToMillis current.updated then
                        ( Dict.insert id item merged, { counts | updated = counts.updated + 1 } )

                    else
                        ( merged, { counts | unchanged = counts.unchanged + 1 } )
    in
    Dict.foldl add ( existing, Counts 0 0 0 ) incoming



-- Saving


{-| To be raised when older versions of the app can no longer read the result.

1.  Only rounds, each with one target and number of arrows for all its ends.
2.  Free shoots and prescribed rounds.

-}
formatVersion : Int
formatVersion =
    2


appName : String
appName =
    "ArcheryScoreKeeper"


encode : Store -> String
encode store =
    Encode.encode 0 <|
        Encode.object
            [ ( "app", Encode.string appName )
            , ( "version", Encode.int formatVersion )
            , ( "rounds", Encode.list encodeRecord (Dict.values store.rounds) )
            , ( "formats", Encode.list encodeCustomFormat (Dict.values store.formats) )
            ]


encodeRecord : Record -> Encode.Value
encodeRecord record =
    Encode.object
        [ ( "id", Encode.string record.id )
        , ( "started", Maybe.withDefault Encode.null (Maybe.map encodeTime record.started) )
        , ( "updated", encodeTime record.updated )
        , ( "finished", Encode.bool record.finished )
        , ( "format"
          , case record.kind of
                Free ->
                    Encode.null

                Prescribed format ->
                    encodeFormat format
          )
        , ( "ends", Scorecard.encode record.scorecard )
        , ( "currentEnd"
          , Encode.object
                (Scorecard.encodeRules record.rules
                    ++ [ ( "positions", Scorecard.encodePositions record.currentEnd ) ]
                )
          )
        ]


encodeCustomFormat : CustomFormat -> Encode.Value
encodeCustomFormat { id, updated, format } =
    Encode.object
        [ ( "id", Encode.string id )
        , ( "updated", encodeTime updated )
        , ( "format", encodeFormat format )
        ]


encodeFormat : Format -> Encode.Value
encodeFormat format =
    Encode.object
        (( "name", Encode.string format.name )
            :: Scorecard.encodeRules format.rules
            ++ [ ( "ends", Encode.int format.ends )
               , ( "arrows", Encode.int format.arrows )
               ]
        )


encodeTime : Posix -> Encode.Value
encodeTime =
    Encode.int << Time.posixToMillis


type Problem
    = NewerVersion
    | Unreadable


{-| One bad round makes everything unreadable, rather than losing it unnoticed.
-}
decode : String -> Result Problem Store
decode json =
    let
        read decoder =
            Decode.decodeString decoder json |> Result.mapError (\_ -> Unreadable)
    in
    read versionDecoder
        |> Result.andThen
            (\version ->
                if version > formatVersion then
                    Err NewerVersion

                else if version == 1 then
                    read (Decode.map (\rounds -> Store rounds Dict.empty) (Decode.field "rounds" (byId version1Decoder)))

                else
                    read
                        (Decode.map2 Store
                            (Decode.field "rounds" (byId recordDecoder))
                            (Decode.field "formats" (byId customFormatDecoder))
                        )
            )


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


byId : Decoder { a | id : String } -> Decoder (Dict String { a | id : String })
byId decoder =
    Decode.list decoder
        |> Decode.map (List.map (\item -> ( item.id, item )) >> Dict.fromList)


recordDecoder : Decoder Record
recordDecoder =
    Decode.map8 Record
        (Decode.field "id" idDecoder)
        (Decode.field "started" (Decode.nullable timeDecoder))
        (Decode.field "updated" timeDecoder)
        (Decode.field "finished" Decode.bool)
        (Decode.field "format" (Decode.map (Maybe.withDefault Free) (Decode.nullable (Decode.map Prescribed formatDecoder))))
        (Decode.field "ends" Scorecard.decoder)
        (Decode.field "currentEnd" Scorecard.rulesDecoder)
        (Decode.at [ "currentEnd", "positions" ] Scorecard.positionsDecoder)


customFormatDecoder : Decoder CustomFormat
customFormatDecoder =
    Decode.map3 CustomFormat
        (Decode.field "id" idDecoder)
        (Decode.field "updated" timeDecoder)
        (Decode.field "format" formatDecoder)


formatDecoder : Decoder Format
formatDecoder =
    Decode.map4 Format
        (Decode.field "name" Decode.string)
        Scorecard.rulesDecoder
        (Decode.field "ends" (upTo Format.maxEnds))
        (Decode.field "arrows" (upTo Format.maxArrows))


upTo : Int -> Decoder Int
upTo most =
    Decode.int
        |> Decode.andThen
            (\number ->
                if number >= 1 && number <= most then
                    Decode.succeed number

                else
                    Decode.fail ("Unexpected number " ++ String.fromInt number)
            )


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



-- Earlier versions


{-| Rounds of version 1 had no required number of ends, so they are free shoots.
-}
version1Decoder : Decoder Record
version1Decoder =
    Scorecard.rulesDecoder
        |> Decode.andThen
            (\rules ->
                Decode.map7 (\id started updated finished -> Record id started updated finished Free)
                    (Decode.field "id" idDecoder)
                    (Decode.field "started" (Decode.nullable timeDecoder))
                    (Decode.field "updated" timeDecoder)
                    (Decode.field "finished" Decode.bool)
                    (Decode.field "ends" (plainEndsDecoder rules))
                    (Decode.succeed rules)
                    (Decode.field "currentEnd" Scorecard.positionsDecoder)
            )


{-| Ends that do not have their own rules.
-}
plainEndsDecoder : Rules -> Decoder Scorecard
plainEndsDecoder rules =
    Decode.list (Decode.map (End rules) Scorecard.entriesDecoder)
        |> Decode.map Scorecard.fromEnds


{-| The single round that the app stored before it kept several, if anything was
shot.
-}
fromLegacy : Posix -> String -> Maybe Record
fromLegacy now json =
    let
        toRecord rules scorecard currentEnd =
            { id = "earlier-" ++ String.fromInt (Time.posixToMillis now)
            , started = Nothing
            , updated = now
            , finished = False
            , kind = Free
            , scorecard = scorecard
            , rules = rules
            , currentEnd = currentEnd
            }

        withRules rules =
            Decode.map2 (toRecord rules)
                (Decode.field "ends" (plainEndsDecoder rules))
                (Decode.field "currentEnd" Scorecard.positionsDecoder)

        -- The very first version stored only the list of ends. Before the
        -- field target was added there were no rules.
        decoder =
            Decode.oneOf
                [ Scorecard.rulesDecoder |> Decode.andThen withRules
                , withRules Target.defaultRules
                , plainEndsDecoder Target.defaultRules
                    |> Decode.map (\scorecard -> toRecord Target.defaultRules scorecard [])
                ]
    in
    case Decode.decodeString decoder json of
        Ok record ->
            if Dict.isEmpty record.scorecard && List.isEmpty record.currentEnd then
                Nothing

            else
                Just record

        Err _ ->
            Nothing
