module Rounds exposing (Counts, CustomArrow, CustomFormat, Kind(..), Merged, Problem(..), Record, Store, arrowChoices, arrowLimit, arrowsAreOpen, changeArrows, decode, defaultArrow, distanceIsOpen, empty, encode, fromLegacy, isComplete, merge, new, newestFirst, nextRules)

{-| Everything the app keeps: the rounds that were shot, and the prescribed
rounds the user made. The browser's storage and exported files have the same
format.
-}

import ArrowType exposing (ArrowType)
import Decoding
import Dict exposing (Dict)
import Format exposing (ArrowRule(..), Format, Stage)
import Json.Decode as Decode exposing (Decoder)
import Json.Encode as Encode
import Scorecard exposing (End, Scorecard)
import Target exposing (Rules)
import Time exposing (Posix)
import Types exposing (FloatPosition)



-- Model


{-| All by id. Without a default arrow it is the standard one.
-}
type alias Store =
    { rounds : Dict String Record
    , formats : Dict String CustomFormat
    , arrows : Dict String CustomArrow
    , defaultArrow : Maybe String
    }


empty : Store
empty =
    Store Dict.empty Dict.empty Dict.empty Nothing


{-| `rules` and `currentEnd` are of the end being shot. Rounds from before the
app kept the date have no `started`. `updated` tells which copy of a round is
the latest when importing. All ends are shot with the same type of arrow, of
which the round keeps its own copy.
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
    , arrow : ArrowType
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


type alias CustomArrow =
    { id : String
    , updated : Posix
    , arrow : ArrowType
    }


defaultArrow : Store -> ArrowType
defaultArrow store =
    store.defaultArrow
        |> Maybe.andThen (\id -> Dict.get id store.arrows)
        |> Maybe.map .arrow
        |> Maybe.withDefault ArrowType.standard


{-| The user's own arrows by name, and the standard ones.
-}
arrowChoices : Store -> List ArrowType
arrowChoices store =
    List.sortBy (.name >> String.toLower) (List.map .arrow (Dict.values store.arrows))
        ++ [ ArrowType.standard ]


{-| The rules are for the first end of a free shoot. The arrow is used unless the
round prescribes another.
-}
new : Posix -> Rules -> ArrowType -> Kind -> Record
new now rules arrow kind =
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

            Prescribed _ ->
                nextRules kind 1 { rules | distance = Nothing }
    , currentEnd = []
    , arrow =
        case kind of
            Prescribed { arrowRule } ->
                case arrowRule of
                    Only prescribed ->
                        prescribed

                    _ ->
                        arrow

            Free ->
                arrow
    }


{-| Whether the shooter can still use another type of arrow.
-}
arrowsAreOpen : Record -> Bool
arrowsAreOpen record =
    case record.kind of
        Free ->
            not record.finished

        Prescribed { arrowRule } ->
            not record.finished
                && (case arrowRule of
                        AnyArrows ->
                            True

                        FixedOnceStarted ->
                            Dict.isEmpty record.scorecard

                        Only _ ->
                            False
                   )


{-| A round has one type of arrow, so all its ends are scored again.
-}
changeArrows : ArrowType -> Record -> Record
changeArrows arrow record =
    { record | arrow = arrow, scorecard = Scorecard.rescore (ArrowType.radius arrow) record.scorecard }


{-| Whether all ends of a prescribed round are shot.
-}
isComplete : Record -> Bool
isComplete record =
    case record.kind of
        Free ->
            False

        Prescribed format ->
            Dict.size record.scorecard >= Format.endCount format


stageOf : Kind -> Int -> Maybe Stage
stageOf kind endNumber =
    case kind of
        Free ->
            Nothing

        Prescribed format ->
            Format.stageOf endNumber format


{-| How many arrows an end must have, if that is prescribed.
-}
arrowLimit : Kind -> Int -> Maybe Int
arrowLimit kind endNumber =
    Maybe.map .arrows (stageOf kind endNumber)


{-| Whether the distance of an end is up to the shooter.
-}
distanceIsOpen : Kind -> Int -> Bool
distanceIsOpen kind endNumber =
    case stageOf kind endNumber of
        Just stage ->
            stage.rules.distance == Nothing

        Nothing ->
            kind == Free


{-| The rules of an end, given those of the end before it. What is not
prescribed stays the same, but a prescribed distance does not carry over.
-}
nextRules : Kind -> Int -> Rules -> Rules
nextRules kind endNumber previous =
    case stageOf kind endNumber of
        Just { rules } ->
            if rules.distance == Nothing && distanceIsOpen kind (endNumber - 1) then
                { rules | distance = previous.distance }

            else
                rules

        Nothing ->
            previous


newestFirst : Store -> List Record
newestFirst store =
    Dict.values store.rounds
        |> List.sortBy (\{ started } -> negate (Maybe.withDefault 0 (Maybe.map Time.posixToMillis started)))



-- Importing


type alias Merged =
    { store : Store
    , rounds : Counts
    , formats : Counts
    , arrows : Counts
    }


type alias Counts =
    { added : Int
    , updated : Int
    , unchanged : Int
    }


{-| Add to what is already here. Of anything that is in both, the one changed
last is kept. Nothing is ever removed. A default arrow that was already chosen
stays.
-}
merge : Store -> Store -> Merged
merge incoming existing =
    let
        ( rounds, roundCounts ) =
            mergeById incoming.rounds existing.rounds

        ( formats, formatCounts ) =
            mergeById incoming.formats existing.formats

        ( arrows, arrowCounts ) =
            mergeById incoming.arrows existing.arrows

        chosenArrow =
            if existing.defaultArrow == Nothing then
                incoming.defaultArrow

            else
                existing.defaultArrow
    in
    Merged (Store rounds formats arrows chosenArrow) roundCounts formatCounts arrowCounts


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
2.  Free shoots and prescribed rounds, with one target for all ends.
3.  Distances, animal targets, and prescribed rounds in stages.
4.  Types of arrows.

-}
formatVersion : Int
formatVersion =
    4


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
            , ( "arrows", Encode.list encodeCustomArrow (Dict.values store.arrows) )
            , ( "defaultArrow", Maybe.withDefault Encode.null (Maybe.map Encode.string store.defaultArrow) )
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
        , ( "arrow", ArrowType.encode record.arrow )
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


encodeCustomArrow : CustomArrow -> Encode.Value
encodeCustomArrow { id, updated, arrow } =
    Encode.object
        [ ( "id", Encode.string id )
        , ( "updated", encodeTime updated )
        , ( "arrow", ArrowType.encode arrow )
        ]


encodeFormat : Format -> Encode.Value
encodeFormat format =
    Encode.object
        [ ( "name", Encode.string format.name )
        , ( "stages", Encode.list encodeStage format.stages )
        , ( "arrowRule", encodeArrowRule format.arrowRule )
        ]


encodeArrowRule : ArrowRule -> Encode.Value
encodeArrowRule rule =
    case rule of
        AnyArrows ->
            Encode.string "any"

        FixedOnceStarted ->
            Encode.string "fixedOnceStarted"

        Only arrow ->
            ArrowType.encode arrow


arrowRuleDecoder : Decoder ArrowRule
arrowRuleDecoder =
    Decode.oneOf
        [ Decode.map Only ArrowType.decoder
        , Decode.string
            |> Decode.andThen
                (\name ->
                    case name of
                        "any" ->
                            Decode.succeed AnyArrows

                        "fixedOnceStarted" ->
                            Decode.succeed FixedOnceStarted

                        _ ->
                            Decode.fail ("Unknown arrow rule " ++ name)
                )
        ]


encodeStage : Stage -> Encode.Value
encodeStage stage =
    Encode.object
        (Scorecard.encodeRules stage.rules
            ++ [ ( "ends", Encode.int stage.ends )
               , ( "arrows", Encode.int stage.arrows )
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
                    read (Decode.map (\rounds -> { empty | rounds = rounds }) (Decode.field "rounds" (byId version1Decoder)))

                else if version == 2 then
                    read (storeDecoder version2FormatDecoder)

                else
                    read (storeDecoder formatDecoder)
            )


storeDecoder : Decoder Format -> Decoder Store
storeDecoder decodeFormat =
    Decode.map4 Store
        (Decode.field "rounds" (byId (recordDecoder decodeFormat)))
        (Decode.field "formats" (byId (customFormatDecoder decodeFormat)))
        (Decoding.optional "arrows" (byId customArrowDecoder) Dict.empty)
        (Decoding.optional "defaultArrow" (Decode.nullable Decode.string) Nothing)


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


recordDecoder : Decoder Format -> Decoder Record
recordDecoder decodeFormat =
    Decode.map8 Record
        (Decode.field "id" idDecoder)
        (Decode.field "started" (Decode.nullable timeDecoder))
        (Decode.field "updated" timeDecoder)
        (Decode.field "finished" Decode.bool)
        (Decode.field "format" (Decode.map (Maybe.withDefault Free) (Decode.nullable (Decode.map Prescribed decodeFormat))))
        (Decode.field "ends" Scorecard.decoder)
        (Decode.field "currentEnd" Scorecard.rulesDecoder)
        (Decode.at [ "currentEnd", "positions" ] Scorecard.positionsDecoder)
        |> Decode.map2 (\arrow withArrow -> withArrow arrow)
            (Decoding.optional "arrow" ArrowType.decoder ArrowType.standard)


customArrowDecoder : Decoder CustomArrow
customArrowDecoder =
    Decode.map3 CustomArrow
        (Decode.field "id" idDecoder)
        (Decode.field "updated" timeDecoder)
        (Decode.field "arrow" ArrowType.decoder)


customFormatDecoder : Decoder Format -> Decoder CustomFormat
customFormatDecoder decodeFormat =
    Decode.map3 CustomFormat
        (Decode.field "id" idDecoder)
        (Decode.field "updated" timeDecoder)
        (Decode.field "format" decodeFormat)


formatDecoder : Decoder Format
formatDecoder =
    Decode.map3 Format
        (Decode.field "name" Decode.string)
        (Decode.field "stages" (Decode.list stageDecoder))
        (Decoding.optional "arrowRule" arrowRuleDecoder AnyArrows)
        |> Decode.andThen
            (\format ->
                if Format.endCount format >= 1 && Format.endCount format <= Format.maxEnds then
                    Decode.succeed format

                else
                    Decode.fail "Unexpected number of ends"
            )


stageDecoder : Decoder Stage
stageDecoder =
    Decode.map3 Stage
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


{-| In version 2 a format was a single stage.
-}
version2FormatDecoder : Decoder Format
version2FormatDecoder =
    Decode.map2 (\name stage -> Format name [ stage ] AnyArrows)
        (Decode.field "name" Decode.string)
        stageDecoder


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
                    |> Decode.map (\withArrow -> withArrow ArrowType.standard)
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
            , arrow = ArrowType.standard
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
