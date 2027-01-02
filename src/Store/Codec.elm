module Store.Codec exposing (Problem(..), decode, encode, fromLegacy)

{-| To save and load everything. The browser's storage and exported files have the same
format.
-}

import Arrow.Part as ArrowPart exposing (PartType)
import Arrow.Rules as ArrowRules
import Arrow.Single as SingleArrow
import Arrow.Type as ArrowType exposing (ArrowType)
import Bow
import Bow.Accessory as Accessory
import Bow.Rules as BowRules
import Decoding
import Dict exposing (Dict)
import Json.Decode as Decode exposing (Decoder)
import Json.Encode as Encode
import Round exposing (Kind(..), Record)
import Round.Format as Format exposing (Format, Stage)
import Round.Scorecard as Scorecard exposing (End, Scorecard)
import Store exposing (CustomAccessory, CustomArrow, CustomBow, CustomFormat, CustomPart, CustomPreset, CustomSingle, CustomType, Store, empty)
import Target exposing (Rules)
import Time exposing (Posix)
import Units



-- Saving


{-| To be raised when older versions of the app can no longer read the result.

1.  Only rounds, each with one target and number of arrows for all its ends.
2.  Free shoots and prescribed rounds, with one target for all ends.
3.  Distances, animal targets, and prescribed rounds in stages.
4.  Types of arrows and their parts.
5.  More than one type of arrows in a round.
6.  Sizes of targets.
7.  Numbered arrows.
8.  Colors of numbered arrows, and settings.
9.  Numbered arrows have only notes, without a description.
10. Bows and their accessories.
11. Presets of accessories.
12. Presets that more than one bow can have.
13. Weights and spine of types of arrows.
14. Notes of ends, and names of rounds.
15. Notes of rounds.
16. Line breaks that score down.

-}
formatVersion : Int
formatVersion =
    16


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
            , ( "arrowParts", Encode.list encodeCustomPart (Dict.values store.parts) )
            , ( "singleArrows", Encode.list encodeCustomSingle (Dict.values store.singles) )
            , ( "showArrowLabels", Encode.bool store.showLabels )
            , ( "units", Units.encode store.units )
            , ( "bows", Encode.list encodeCustomBow (Dict.values store.bows) )
            , ( "defaultBow", Maybe.withDefault Encode.null (Maybe.map Encode.string store.defaultBow) )
            , ( "bowCategories", Encode.list encodeCustomType (Dict.values store.categories) )
            , ( "accessoryTypes", Encode.list encodeCustomType (Dict.values store.accessoryTypes) )
            , ( "presets", Encode.list encodeCustomPreset (Dict.values store.presets) )
            , ( "accessories", Encode.list encodeCustomAccessory (Dict.values store.accessories) )
            ]


{-| Shot arrows that are not of the type of the round have its place in
`otherArrows`. Ends shot with a bow have its place in `bows`.
-}
encodeRecord : Record -> Encode.Value
encodeRecord record =
    let
        others =
            List.filter ((/=) record.arrow) (Round.arrowsUsed record)

        encodeArrow arrow =
            List.indexedMap Tuple.pair others
                |> List.filter (\( _, other ) -> other == arrow)
                |> List.map (\( index, _ ) -> ( "arrow", Encode.int index ))

        bows =
            List.filterMap identity (Round.distinctBows (record.bow :: Scorecard.bows record.scorecard))

        encodeBow bow =
            List.indexedMap Tuple.pair bows
                |> List.filter (\( _, other ) -> Just other == bow)
                |> List.map (\( index, _ ) -> ( "bow", Encode.int index ))
    in
    Encode.object
        ([ ( "id", Encode.string record.id )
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
         , ( "tracksSingles", Encode.bool record.tracksSingles )
         , ( "otherArrows", Encode.list ArrowType.encode others )
         , ( "bows", Encode.list Bow.encodeShot bows )
         , ( "ends", Scorecard.encode encodeBow encodeArrow record.scorecard )
         , ( "currentEnd"
           , Encode.object
                (Scorecard.encodeRules record.rules
                    ++ encodeBow record.bow
                    ++ [ ( "positions", Scorecard.encodePlaced encodeArrow record.currentEnd ) ]
                    ++ Scorecard.encodeNote record.note
                )
           )
         ]
            ++ (if record.name == "" then
                    []

                else
                    [ ( "name", Encode.string record.name ) ]
               )
            ++ Scorecard.encodeNote record.roundNote
        )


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


encodeCustomBow : CustomBow -> Encode.Value
encodeCustomBow { id, updated, bow } =
    Encode.object
        ([ ( "id", Encode.string id )
         , ( "updated", encodeTime updated )
         ]
            ++ Bow.encode bow
        )


encodeCustomPreset : CustomPreset -> Encode.Value
encodeCustomPreset { id, updated, preset } =
    Encode.object
        ([ ( "id", Encode.string id )
         , ( "updated", encodeTime updated )
         ]
            ++ Accessory.encodePreset preset
        )


encodeCustomAccessory : CustomAccessory -> Encode.Value
encodeCustomAccessory { id, updated, accessory } =
    Encode.object
        ([ ( "id", Encode.string id )
         , ( "updated", encodeTime updated )
         ]
            ++ Accessory.encode accessory
        )


encodeCustomType : CustomType -> Encode.Value
encodeCustomType { updated, partType } =
    Encode.object
        [ ( "updated", encodeTime updated )
        , ( "type", ArrowPart.encode partType )
        ]


encodeCustomSingle : CustomSingle -> Encode.Value
encodeCustomSingle { id, updated, set, single } =
    Encode.object
        ([ ( "id", Encode.string id )
         , ( "updated", encodeTime updated )
         , ( "arrow", Encode.string set )
         ]
            ++ SingleArrow.encode single
        )


encodeCustomPart : CustomPart -> Encode.Value
encodeCustomPart { updated, part, partType } =
    Encode.object
        [ ( "part", Encode.string (ArrowPart.partId part) )
        , ( "updated", encodeTime updated )
        , ( "type", ArrowPart.encode partType )
        ]


encodeFormat : Format -> Encode.Value
encodeFormat format =
    Encode.object
        [ ( "name", Encode.string format.name )
        , ( "stages", Encode.list encodeStage format.stages )
        , ( "arrowRules", ArrowRules.encode format.arrowRules )
        , ( "bowRules", BowRules.encode format.bowRules )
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
    Decode.map8 Store
        (Decode.field "rounds" (byId (recordDecoder decodeFormat)))
        (Decode.field "formats" (byId (customFormatDecoder decodeFormat)))
        (Decoding.optional "arrows" (byId customArrowDecoder) Dict.empty)
        (Decoding.optional "defaultArrow" (Decode.nullable Decode.string) Nothing)
        (Decoding.optional "arrowParts" (byId customPartDecoder) Dict.empty)
        (Decoding.optional "singleArrows" (byId customSingleDecoder) Dict.empty)
        (Decoding.optional "showArrowLabels" Decode.bool True)
        (Decoding.optional "units" Units.decoder Units.Mixed)
        |> with (Decoding.optional "bows" (byId customBowDecoder) Dict.empty)
        |> with (Decoding.optional "defaultBow" (Decode.nullable Decode.string) Nothing)
        |> with (Decoding.optional "bowCategories" (byId (customTypeDecoder "bow category" Bow.builtInCategories)) Dict.empty)
        |> with (Decoding.optional "accessories" (byId customAccessoryDecoder) Dict.empty)
        |> with (Decoding.optional "accessoryTypes" (byId (customTypeDecoder "type of accessory" Accessory.builtInKinds)) Dict.empty)
        |> with presetsDecoder


{-| For more fields than `Decode.map8` can have.
-}
with : Decoder a -> Decoder (a -> b) -> Decoder b
with =
    Decode.map2 (|>)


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
    Decode.map3 (recordWithArrowsDecoder decodeFormat)
        (Decoding.optional "bows" (Decode.list Bow.shotDecoder) [])
        (Decoding.optional "arrow" ArrowType.decoder ArrowType.standard)
        (Decoding.optional "otherArrows" (Decode.list ArrowType.decoder) [])
        |> Decode.andThen identity


recordWithArrowsDecoder : Decoder Format -> List Bow.Shot -> ArrowType -> List ArrowType -> Decoder Record
recordWithArrowsDecoder decodeFormat bows arrow others =
    let
        oneOf choices =
            Decode.int
                |> Decode.andThen
                    (\index ->
                        case ( index >= 0, List.drop index choices ) of
                            ( True, chosen :: _ ) ->
                                Decode.succeed chosen

                            _ ->
                                Decode.fail "Unknown arrow or bow"
                    )

        arrowDecoder =
            Decoding.optional "arrow" (oneOf others) arrow

        bowDecoder =
            Decoding.optional "bow" (Decode.map Just (oneOf bows)) Nothing
    in
    Decode.map8 Record
        (Decode.field "id" idDecoder)
        (Decode.field "started" (Decode.nullable timeDecoder))
        (Decode.field "updated" timeDecoder)
        (Decode.field "finished" Decode.bool)
        (Decode.field "format" (Decode.map (Maybe.withDefault Free) (Decode.nullable (Decode.map Prescribed decodeFormat))))
        (Decode.field "ends" (Scorecard.decoder bowDecoder arrowDecoder))
        (Decode.field "currentEnd" Scorecard.rulesDecoder)
        (Decode.at [ "currentEnd", "positions" ] (Scorecard.placedDecoder arrowDecoder))
        |> with (Decode.succeed arrow)
        |> with (Decoding.optional "tracksSingles" Decode.bool True)
        |> with (Decode.field "currentEnd" bowDecoder)
        |> with (Decode.field "currentEnd" Scorecard.noteDecoder)
        |> with (Decoding.optional "name" nameDecoder "")
        |> with Scorecard.noteDecoder


nameDecoder : Decoder String
nameDecoder =
    Decode.string
        |> Decode.andThen
            (\name ->
                if String.length name <= Round.longestName then
                    Decode.succeed name

                else
                    Decode.fail "The name is too long"
            )


customArrowDecoder : Decoder CustomArrow
customArrowDecoder =
    Decode.map3 CustomArrow
        (Decode.field "id" idDecoder)
        (Decode.field "updated" timeDecoder)
        (Decode.field "arrow" ArrowType.decoder)


customBowDecoder : Decoder CustomBow
customBowDecoder =
    Decode.field "id" idDecoder
        |> Decode.andThen
            (\id ->
                Decode.map2 (CustomBow id)
                    (Decode.field "updated" timeDecoder)
                    (Bow.decoder id)
            )


{-| In version 11 they were stored with the bows.
-}
presetsDecoder : Decoder (Dict String CustomPreset)
presetsDecoder =
    let
        fromBow =
            Decode.map2 Tuple.pair
                (Decode.field "id" idDecoder)
                (Decode.field "updated" timeDecoder)
                |> Decode.andThen
                    (\( bowId, updated ) ->
                        Decoding.optional "presets" (Bow.earlierPresets bowId) []
                            |> Decode.map (List.map (\( id, preset ) -> ( id, CustomPreset id updated preset )))
                    )

        fromBows =
            Decode.map (List.concat >> Dict.fromList) (Decode.list fromBow)
    in
    Decode.maybe (Decode.field "presets" Decode.value)
        |> Decode.andThen
            (\found ->
                if found == Nothing then
                    Decoding.optional "bows" fromBows Dict.empty

                else
                    Decode.field "presets" (byId customPresetDecoder)
            )


customPresetDecoder : Decoder CustomPreset
customPresetDecoder =
    Decode.map3 CustomPreset
        (Decode.field "id" idDecoder)
        (Decode.field "updated" timeDecoder)
        Accessory.presetDecoder


customAccessoryDecoder : Decoder CustomAccessory
customAccessoryDecoder =
    Decode.map3 CustomAccessory
        (Decode.field "id" idDecoder)
        (Decode.field "updated" timeDecoder)
        Accessory.decoder


customTypeDecoder : String -> List PartType -> Decoder CustomType
customTypeDecoder what known =
    Decode.map2 (\updated partType -> CustomType partType.id updated partType)
        (Decode.field "updated" timeDecoder)
        (Decode.field "type" (ArrowPart.typeDecoder what known))


customSingleDecoder : Decoder CustomSingle
customSingleDecoder =
    Decode.map4 CustomSingle
        (Decode.field "id" idDecoder)
        (Decode.field "updated" timeDecoder)
        (Decode.field "arrow" idDecoder)
        SingleArrow.decoder


customPartDecoder : Decoder CustomPart
customPartDecoder =
    Decode.field "part" ArrowPart.partDecoder
        |> Decode.andThen
            (\part ->
                Decode.map2 (\updated partType -> Store.customPart updated part partType)
                    (Decode.field "updated" timeDecoder)
                    (Decode.field "type" (ArrowPart.decoder part))
            )


customFormatDecoder : Decoder Format -> Decoder CustomFormat
customFormatDecoder decodeFormat =
    Decode.map3 CustomFormat
        (Decode.field "id" idDecoder)
        (Decode.field "updated" timeDecoder)
        (Decode.field "format" decodeFormat)


formatDecoder : Decoder Format
formatDecoder =
    Decode.map4 Format
        (Decode.field "name" Decode.string)
        (Decode.field "stages" (Decode.list stageDecoder))
        (Decoding.optional "arrowRules" ArrowRules.decoder ArrowRules.any)
        (Decoding.optional "bowRules" BowRules.decoder BowRules.any)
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
    Decode.map2 (\name stage -> Format name [ stage ] ArrowRules.any BowRules.any)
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
                    (Decode.field "currentEnd" (Scorecard.placedDecoder (Decode.succeed ArrowType.standard)))
                    |> Decode.map (\withArrow -> withArrow ArrowType.standard True Nothing "" "" "")
            )


{-| Ends that do not have their own rules.
-}
plainEndsDecoder : Rules -> Decoder Scorecard
plainEndsDecoder rules =
    Decode.list (Decode.map (\entries -> End rules Nothing entries "") (Scorecard.entriesDecoder (Decode.succeed ArrowType.standard)))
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
            , tracksSingles = True
            , bow = Nothing
            , note = ""
            , name = ""
            , roundNote = ""
            }

        withRules rules =
            Decode.map2 (toRecord rules)
                (Decode.field "ends" (plainEndsDecoder rules))
                (Decode.field "currentEnd" (Scorecard.placedDecoder (Decode.succeed ArrowType.standard)))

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
