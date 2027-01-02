module Rounds exposing (Counts, CustomAccessory, CustomArrow, CustomBow, CustomFormat, CustomPart, CustomPreset, CustomSingle, CustomType, Kind(..), Merged, Problem(..), Record, ShotResult, Store, TypeOf(..), accessoryChoices, addSingles, allowsArrow, allowsBow, arrowChoices, arrowLimit, arrowProblems, arrowsAreOpen, arrowsCanMix, arrowsUsed, attach, attached, bowChoices, bowFor, bowProblems, bowsUsed, bowsWithPreset, decode, defaultArrow, distanceIsOpen, empty, encode, fromLegacy, isComplete, merge, new, newestFirst, nextRules, ownTypes, partTypes, presetChoices, presetsFor, removeAccessory, removeBow, removePart, removePreset, removeSingle, removeType, results, saveAccessory, saveBow, savePart, savePreset, saveSingle, saveType, singlesFor, singlesOf, sizeIsOpen, typesOf, useBowForAll, useForAll)

{-| Everything the app keeps: the rounds that were shot, and the prescribed
rounds the user made. The browser's storage and exported files have the same
format.
-}

import Arrow.Part as ArrowPart exposing (Part, PartType)
import Arrow.Rules as ArrowRules
import Arrow.Single as SingleArrow exposing (SingleArrow, Tag)
import Arrow.Type as ArrowType exposing (ArrowType, Placed)
import Bow exposing (Bow)
import Bow.Accessory as Accessory exposing (Accessory)
import Bow.Rules as BowRules
import Decoding
import Dict exposing (Dict)
import Json.Decode as Decode exposing (Decoder)
import Json.Encode as Encode
import Round.Format as Format exposing (Format, Stage)
import Round.Scorecard as Scorecard exposing (End, Scorecard)
import Target exposing (Face, Rules)
import Target.Types exposing (Score)
import Time exposing (Posix)
import Units exposing (Units)



-- Model


{-| All by id. Without a default arrow it is the standard one.
-}
type alias Store =
    { rounds : Dict String Record
    , formats : Dict String CustomFormat
    , arrows : Dict String CustomArrow
    , defaultArrow : Maybe String
    , parts : Dict String CustomPart
    , singles : Dict String CustomSingle
    , showLabels : Bool
    , units : Units
    , bows : Dict String CustomBow
    , defaultBow : Maybe String
    , categories : Dict String CustomType
    , accessories : Dict String CustomAccessory
    , accessoryTypes : Dict String CustomType
    , presets : Dict String CustomPreset
    }


empty : Store
empty =
    Store Dict.empty Dict.empty Dict.empty Nothing Dict.empty Dict.empty True Units.Mixed Dict.empty Nothing Dict.empty Dict.empty Dict.empty Dict.empty


{-| `rules` and `currentEnd` are of the end being shot. Rounds from before the
app kept the date have no `started`. `updated` tells which copy of a round is
the latest when importing. `arrow` is for the arrows still to be shot. The
ones that were shot have their own, so types can be mixed. All are copies, so
that later changes do not affect the round. With `tracksSingles` the numbers of
arrows are filled in, if they have them. `bow` is for the end being shot.
-}
type alias Record =
    { id : String
    , started : Maybe Posix
    , updated : Posix
    , finished : Bool
    , kind : Kind
    , scorecard : Scorecard
    , rules : Rules
    , currentEnd : List Placed
    , arrow : ArrowType
    , tracksSingles : Bool
    , bow : Maybe Bow.Shot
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


{-| A type of shaft, tip or fletching that the user added.
-}
type alias CustomPart =
    { id : String
    , updated : Posix
    , part : Part
    , partType : PartType
    }


{-| A numbered arrow. `set` is the id of the type of arrows it belongs to.
-}
type alias CustomSingle =
    { id : String
    , updated : Posix
    , set : String
    , single : SingleArrow
    }


type alias CustomBow =
    { id : String
    , updated : Posix
    , bow : Bow
    }


type alias CustomPreset =
    { id : String
    , updated : Posix
    , preset : Accessory.Preset
    }


type alias CustomAccessory =
    { id : String
    , updated : Posix
    , accessory : Accessory
    }


{-| A category of bows or type of accessory that the user added. The id is that of
the type.
-}
type alias CustomType =
    { id : String
    , updated : Posix
    , partType : PartType
    }


type TypeOf
    = BowCategory
    | AccessoryType


{-| The numbered arrows of a type, in order.
-}
singlesOf : String -> Store -> List CustomSingle
singlesOf set store =
    Dict.values store.singles
        |> List.filter (\item -> item.set == set)
        |> SingleArrow.inOrder (.single >> .label)


{-| The ones to shoot with. A round has a copy of the type of arrows, so if that
was changed since it is found by name.
-}
singlesFor : Store -> ArrowType -> List Tag
singlesFor store arrow =
    let
        named =
            List.filter (\item -> String.toLower item.arrow.name == String.toLower arrow.name) (Dict.values store.arrows)
    in
    case List.filter (\item -> item.arrow == arrow) (Dict.values store.arrows) ++ named of
        { id } :: _ ->
            singlesOf id store
                |> List.filter (.single >> .inUse)
                |> List.map (\item -> Tag item.id item.single.label item.single.color)

        [] ->
            []


{-| Number arrows from 1. The same arrows get the same ids on every device.
-}
addSingles : Posix -> String -> Int -> Store -> Store
addSingles now set count store =
    let
        add number singles =
            let
                id =
                    set ++ "-" ++ String.fromInt number
            in
            Dict.insert id (CustomSingle id now set (SingleArrow.plain (String.fromInt number))) singles
    in
    { store | singles = List.foldl add store.singles (List.range 1 count) }


{-| Rounds show the new label and color too.
-}
saveSingle : CustomSingle -> Store -> Store
saveSingle item store =
    updateLabels { store | singles = Dict.insert item.id item store.singles }


removeSingle : String -> Store -> Store
removeSingle id store =
    { store | singles = Dict.remove id store.singles }


updateLabels : Store -> Store
updateLabels store =
    let
        update tag =
            case Dict.get tag.id store.singles of
                Just { single } ->
                    { tag | label = single.label, color = single.color }

                Nothing ->
                    tag

        inRecord _ record =
            { record
                | scorecard = Scorecard.mapSingles update record.scorecard
                , currentEnd = List.map (\placed -> { placed | single = Maybe.map update placed.single }) record.currentEnd
            }
    in
    { store | rounds = Dict.map inRecord store.rounds }


type alias ShotResult =
    { id : String
    , face : Face
    , score : Score
    }


{-| Every shot in the saved ends with one of these numbered arrows.
-}
results : List String -> Store -> List ShotResult
results ids store =
    let
        ofEnd end =
            List.filterMap
                (\entry ->
                    case entry.single of
                        Just { id } ->
                            if List.member id ids then
                                Just (ShotResult id end.rules.face entry.score)

                            else
                                Nothing

                        Nothing ->
                            Nothing
                )
                end.entries
    in
    Dict.values store.rounds
        |> List.concatMap (.scorecard >> Dict.values)
        |> List.concatMap ofEnd


customPart : Posix -> Part -> PartType -> CustomPart
customPart updated part partType =
    { id = partKey part partType
    , updated = updated
    , part = part
    , partType = partType
    }


partKey : Part -> PartType -> String
partKey part partType =
    ArrowPart.partId part ++ "/" ++ partType.id


{-| The ones of the app, and then the user's own by name.
-}
partTypes : Store -> Part -> List PartType
partTypes store part =
    ArrowPart.builtIn part
        ++ (Dict.values store.parts
                |> List.filter (\item -> item.part == part)
                |> List.map .partType
                |> List.sortBy (.name >> String.toLower)
           )


{-| Add a type, or change the one that it replaces everywhere it is used. Even
in the rounds, since it makes no difference for their scores.
-}
savePart : Posix -> Part -> Maybe PartType -> PartType -> Store -> Store
savePart now part replaced partType store =
    let
        changed =
            case replaced of
                Just old ->
                    replacePart (always now) part old.id partType (removePart part old store)

                Nothing ->
                    store
    in
    -- Arrows also have copies of types that count as this one.
    updateCopies (always now)
        { changed | parts = Dict.insert (partKey part partType) (customPart now part partType) changed.parts }


{-| Let everything use the types as they are in the store.
-}
updateCopies : (Posix -> Posix) -> Store -> Store
updateCopies touch store =
    List.foldl (\{ part, partType } -> replacePart touch part partType.id partType) store (Dict.values store.parts)


{-| Arrows and rounds that use the type keep their copy.
-}
removePart : Part -> PartType -> Store -> Store
removePart part partType store =
    { store | parts = Dict.remove (partKey part partType) store.parts }


{-| By name.
-}
bowChoices : Store -> List CustomBow
bowChoices store =
    List.sortBy (.bow >> .name >> String.toLower) (Dict.values store.bows)


{-| The copy for a round.
-}
bowFor : Store -> Maybe String -> Maybe Bow.Shot
bowFor store id =
    Maybe.andThen (\known -> Dict.get known store.bows) id
        |> Maybe.map (\item -> Bow.toShot item.id (attached store item.bow.accessories) item.bow)


{-| The accessories with these ids, without deleted ones.
-}
attached : Store -> List String -> List Accessory.Shot
attached store ids =
    accessoryChoices store
        |> List.filter (\item -> List.member item.id ids)
        |> List.map (\item -> Accessory.toShot item.id item.accessory)


{-| The bow as it would be with each of its presets, and whether it already has the
same accessories.
-}
presetsFor : Store -> Bow.Shot -> List { name : String, bow : Bow.Shot, isOn : Bool }
presetsFor store bow =
    let
        ids =
            List.map .id >> List.sort

        withPreset { preset } =
            let
                accessories =
                    attached store preset.accessories
            in
            { name = preset.name, bow = { bow | accessories = accessories }, isOn = ids accessories == ids bow.accessories }
    in
    Dict.get bow.id store.bows
        |> Maybe.map (\item -> List.map withPreset (List.filter (\{ id } -> List.member id item.bow.presets) (presetChoices store)))
        |> Maybe.withDefault []


{-| By name.
-}
presetChoices : Store -> List CustomPreset
presetChoices store =
    List.sortBy (.preset >> .name >> String.toLower) (Dict.values store.presets)


{-| By name.
-}
bowsWithPreset : String -> Store -> List CustomBow
bowsWithPreset id store =
    List.filter (\{ bow } -> List.member id bow.presets) (bowChoices store)


{-| The preset can be used for only the bows with these ids. A bow that has it on
changes with it, but rounds keep their copy.
-}
savePreset : CustomPreset -> List String -> Store -> Store
savePreset item bowIds store =
    let
        known accessories =
            List.map .id (attached store accessories)

        isOn bow =
            case Dict.get item.id store.presets of
                Just { preset } ->
                    List.member item.id bow.presets && known preset.accessories == known bow.accessories

                Nothing ->
                    False

        inBow id bow =
            let
                others =
                    List.filter ((/=) item.id) bow.presets
            in
            if not (List.member id bowIds) then
                { bow | presets = others }

            else if isOn bow then
                { bow | accessories = item.preset.accessories }

            else if List.member item.id bow.presets then
                bow

            else
                { bow | presets = others ++ [ item.id ] }
    in
    { store
        | presets = Dict.insert item.id item store.presets
        , bows = Dict.map (\id -> changeItem (always item.updated) (\custom -> { custom | bow = inBow id custom.bow })) store.bows
    }


{-| The bows keep what is on them.
-}
removePreset : String -> Store -> Store
removePreset id store =
    { store | presets = Dict.remove id store.presets }


{-| Swap what is on a bow for what is on this copy of it.
-}
attach : Posix -> Bow.Shot -> Store -> Store
attach now { id, accessories } store =
    let
        change item =
            let
                bow =
                    item.bow
            in
            { item | updated = now, bow = { bow | accessories = List.map .id accessories } }
    in
    { store | bows = Dict.update id (Maybe.map change) store.bows }


{-| By name.
-}
accessoryChoices : Store -> List CustomAccessory
accessoryChoices store =
    List.sortBy (.accessory >> .name >> String.toLower) (Dict.values store.accessories)


{-| Rounds keep their copy as it is.
-}
saveAccessory : CustomAccessory -> Store -> Store
saveAccessory item store =
    { store | accessories = Dict.insert item.id item store.accessories }


removeAccessory : String -> Store -> Store
removeAccessory id store =
    { store | accessories = Dict.remove id store.accessories }


{-| Rounds show the new name too. Someone's first bow is most likely the one
they use.
-}
saveBow : CustomBow -> Store -> Store
saveBow item store =
    updateBowNames
        { store
            | bows = Dict.insert item.id item store.bows
            , defaultBow =
                if Dict.isEmpty store.bows then
                    Just item.id

                else
                    store.defaultBow
        }


{-| Rounds keep their copy.
-}
removeBow : String -> Store -> Store
removeBow id store =
    { store
        | bows = Dict.remove id store.bows
        , defaultBow =
            if store.defaultBow == Just id then
                Nothing

            else
                store.defaultBow
    }


updateBowNames : Store -> Store
updateBowNames store =
    let
        update bow =
            case Dict.get bow.id store.bows of
                Just item ->
                    { bow | name = item.bow.name }

                Nothing ->
                    bow
    in
    { store | rounds = Dict.map (\_ -> mapBows update) store.rounds }


mapBows : (Bow.Shot -> Bow.Shot) -> Record -> Record
mapBows change record =
    { record
        | bow = Maybe.map change record.bow
        , scorecard = Scorecard.mapBows (Maybe.map change) record.scorecard
    }


{-| The ones of the app, and then the user's own by name.
-}
typesOf : TypeOf -> Store -> List PartType
typesOf what store =
    case what of
        BowCategory ->
            Bow.builtInCategories ++ ownTypes what store

        AccessoryType ->
            Accessory.builtInKinds ++ ownTypes what store


ownTypes : TypeOf -> Store -> List PartType
ownTypes what store =
    List.sortBy (.name >> String.toLower) (List.map .partType (Dict.values (customTypes what store)))


customTypes : TypeOf -> Store -> Dict String CustomType
customTypes what store =
    case what of
        BowCategory ->
            store.categories

        AccessoryType ->
            store.accessoryTypes


mapCustomTypes : TypeOf -> (Dict String CustomType -> Dict String CustomType) -> Store -> Store
mapCustomTypes what change store =
    case what of
        BowCategory ->
            { store | categories = change store.categories }

        AccessoryType ->
            { store | accessoryTypes = change store.accessoryTypes }


{-| Add a type, or change the one that it replaces everywhere it is used.
-}
saveType : Posix -> TypeOf -> Maybe PartType -> PartType -> Store -> Store
saveType now what replaced partType store =
    let
        changed =
            case replaced of
                Just old ->
                    replaceType (always now) what old.id partType (removeType what old store)

                Nothing ->
                    store
    in
    -- There are also copies of types that count as this one.
    updateTypes (always now) what (mapCustomTypes what (Dict.insert partType.id (CustomType partType.id now partType)) changed)


{-| What uses the type keeps its copy.
-}
removeType : TypeOf -> PartType -> Store -> Store
removeType what partType =
    mapCustomTypes what (Dict.remove partType.id)


updateTypes : (Posix -> Posix) -> TypeOf -> Store -> Store
updateTypes touch what store =
    List.foldl (\{ partType } -> replaceType touch what partType.id partType) store (Dict.values (customTypes what store))


{-| What was attached to a bow in a round never changes, so neither do the types
of accessories there.
-}
replaceType : (Posix -> Posix) -> TypeOf -> String -> PartType -> Store -> Store
replaceType touch what oldId partType store =
    let
        replace used =
            if used.id == oldId then
                partType

            else
                used

        replaceId id =
            if id == oldId then
                partType.id

            else
                id

        inType other =
            { other | countsAs = List.map replaceId other.countsAs }

        inRules rules =
            case what of
                BowCategory ->
                    { rules | categories = List.map replace rules.categories }

                AccessoryType ->
                    { rules | forbidden = List.map replace rules.forbidden }

        inFormat format =
            { format | bowRules = inRules format.bowRules }

        changed =
            mapCustomTypes what
                (Dict.map (\_ -> changeItem touch (\item -> { item | partType = inType item.partType })))
                { store | formats = Dict.map (\_ -> changeItem touch (\item -> { item | format = inFormat item.format })) store.formats }
    in
    case what of
        BowCategory ->
            let
                inBow bow =
                    { bow | category = Maybe.map replace bow.category }

                inRecord record =
                    mapBows inBow
                        { record
                            | kind =
                                case record.kind of
                                    Free ->
                                        Free

                                    Prescribed format ->
                                        Prescribed (inFormat format)
                        }
            in
            { changed
                | bows = Dict.map (\_ -> changeItem touch (\item -> { item | bow = inBow item.bow })) store.bows
                , rounds = Dict.map (\_ -> inRecord) store.rounds
            }

        AccessoryType ->
            let
                inAccessory accessory =
                    { accessory | kind = Maybe.map replace accessory.kind }
            in
            { changed | accessories = Dict.map (\_ -> changeItem touch (\item -> { item | accessory = inAccessory item.accessory })) store.accessories }


{-| Only what really changed gets a new time.
-}
changeItem : (Posix -> Posix) -> ({ a | updated : Posix } -> { a | updated : Posix }) -> { a | updated : Posix } -> { a | updated : Posix }
changeItem touch inItem item =
    let
        changed =
            inItem item
    in
    if changed == item then
        item

    else
        { changed | updated = touch item.updated }


{-| `touch` gives the new time of the last change for what was changed.
-}
replacePart : (Posix -> Posix) -> Part -> String -> PartType -> Store -> Store
replacePart touch part oldId partType store =
    let
        replace used =
            if used.id == oldId then
                partType

            else
                used

        inArrow =
            ArrowPart.mapPart part replace

        inFormat format =
            { format | arrowRules = ArrowPart.mapAllowed part replace format.arrowRules }

        inRecord record =
            { record
                | arrow = inArrow record.arrow
                , scorecard = Scorecard.mapArrows inArrow record.scorecard
                , currentEnd = List.map (\placed -> { placed | arrow = inArrow placed.arrow }) record.currentEnd
                , kind =
                    case record.kind of
                        Free ->
                            Free

                        Prescribed format ->
                            Prescribed (inFormat format)
            }

        inPart item =
            if item.part == part then
                let
                    other =
                        item.partType

                    replaceId id =
                        if id == oldId then
                            partType.id

                        else
                            id
                in
                { item | partType = { other | countsAs = List.map replaceId other.countsAs } }

            else
                item
    in
    { store
        | arrows = Dict.map (\_ -> changeItem touch (\item -> { item | arrow = inArrow item.arrow })) store.arrows
        , formats = Dict.map (\_ -> changeItem touch (\item -> { item | format = inFormat item.format })) store.formats
        , parts = Dict.map (\_ -> changeItem touch inPart) store.parts
        , rounds = Dict.map (\_ -> inRecord) store.rounds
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


{-| The rules are for the first end of a free shoot.
-}
new : Posix -> Rules -> ArrowType -> Maybe Bow.Shot -> Kind -> Record
new now rules arrow bow kind =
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
                nextRules kind 1 { rules | distance = Nothing, size = Nothing }
    , currentEnd = []
    , arrow = arrow
    , tracksSingles = True
    , bow = bow
    }


{-| Whether the shooter can still use another type of arrow.
-}
arrowsAreOpen : Record -> Bool
arrowsAreOpen record =
    not record.finished
        && (case record.kind of
                Free ->
                    True

                Prescribed { arrowRules } ->
                    not arrowRules.sameAllRound || Dict.isEmpty record.scorecard
           )


{-| Why the arrows may not be used.
-}
arrowProblems : Kind -> ArrowType -> List String
arrowProblems kind arrow =
    case kind of
        Free ->
            []

        Prescribed { arrowRules } ->
            ArrowRules.problems arrowRules arrow


allowsArrow : Kind -> ArrowType -> Bool
allowsArrow kind arrow =
    List.isEmpty (arrowProblems kind arrow)


{-| Why the bow may not be used, or why there has to be one.
-}
bowProblems : Kind -> Maybe Bow.Shot -> List String
bowProblems kind bow =
    case kind of
        Free ->
            []

        Prescribed { bowRules } ->
            BowRules.problems bowRules bow


allowsBow : Kind -> Maybe Bow.Shot -> Bool
allowsBow kind bow =
    List.isEmpty (bowProblems kind bow)


{-| The bows of the saved ends, each only once.
-}
bowsUsed : Record -> List (Maybe Bow.Shot)
bowsUsed record =
    distinctBows (Scorecard.bows record.scorecard)


distinctBows : List (Maybe Bow.Shot) -> List (Maybe Bow.Shot)
distinctBows =
    List.foldl
        (\bow found ->
            if List.member bow found then
                found

            else
                bow :: found
        )
        []
        >> List.reverse


useBowForAll : Maybe Bow.Shot -> Record -> Record
useBowForAll bow record =
    { record | bow = bow, scorecard = Scorecard.mapBows (always bow) record.scorecard }


{-| Whether the arrows of a round may be of different types.
-}
arrowsCanMix : Record -> Bool
arrowsCanMix record =
    case record.kind of
        Free ->
            True

        Prescribed { arrowRules } ->
            not arrowRules.sameAllRound


{-| The types of the arrows that were shot, each only once.
-}
arrowsUsed : Record -> List ArrowType
arrowsUsed record =
    (Scorecard.arrows record.scorecard ++ List.map .arrow record.currentEnd)
        |> List.foldl
            (\arrow found ->
                if List.member arrow found then
                    found

                else
                    arrow :: found
            )
            []
        |> List.reverse


{-| As if the whole round was shot with this type. The saved ends are scored
again.
-}
useForAll : List Tag -> ArrowType -> Record -> Record
useForAll tags arrow record =
    { record
        | arrow = arrow
        , scorecard = Scorecard.useForAll tags arrow record.scorecard
        , currentEnd =
            List.map2 (\placed single -> { placed | arrow = arrow, single = single })
                record.currentEnd
                (SingleArrow.assign tags (List.map .single record.currentEnd))
    }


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


{-| Whether the size of the target of an end is up to the shooter.
-}
sizeIsOpen : Kind -> Int -> Bool
sizeIsOpen kind endNumber =
    case stageOf kind endNumber of
        Just stage ->
            stage.rules.size == Nothing

        Nothing ->
            kind == Free


{-| The rules of an end, given those of the end before it. What is not
prescribed stays the same, but a prescribed distance or size does not carry over.
-}
nextRules : Kind -> Int -> Rules -> Rules
nextRules kind endNumber previous =
    case stageOf kind endNumber of
        Just { rules } ->
            { rules
                | distance =
                    if rules.distance == Nothing && distanceIsOpen kind (endNumber - 1) then
                        previous.distance

                    else
                        rules.distance
                , size =
                    if rules.size /= Nothing then
                        rules.size

                    else if previous.size /= Nothing && previous.face == rules.face && sizeIsOpen kind (endNumber - 1) then
                        previous.size

                    else
                        Target.usualSize rules.face
            }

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
    , parts : Counts
    , singles : Counts
    , bows : Counts
    , categories : Counts
    , accessories : Counts
    , accessoryTypes : Counts
    , presets : Counts
    }


type alias Counts =
    { added : Int
    , updated : Int
    , unchanged : Int
    }


{-| Add to what is already here. Of anything that is in both, the one changed
last is kept. Nothing is ever removed. Default arrows and a default bow that were
already chosen stay.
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

        ( parts, partCounts ) =
            mergeById incoming.parts existing.parts

        ( singles, singleCounts ) =
            mergeById incoming.singles existing.singles

        ( bows, bowCounts ) =
            mergeById incoming.bows existing.bows

        ( categories, categoryCounts ) =
            mergeById incoming.categories existing.categories

        ( accessories, accessoryCounts ) =
            mergeById incoming.accessories existing.accessories

        ( accessoryTypes, accessoryTypeCounts ) =
            mergeById incoming.accessoryTypes existing.accessoryTypes

        ( presets, presetCounts ) =
            mergeById incoming.presets existing.presets

        chosenBow =
            if existing.defaultBow == Nothing then
                incoming.defaultBow

            else
                existing.defaultBow

        chosenArrow =
            if existing.defaultArrow == Nothing then
                incoming.defaultArrow

            else
                existing.defaultArrow
    in
    -- Both may have used a different version of the same type.
    { store =
        Store rounds formats arrows chosenArrow parts singles existing.showLabels existing.units bows chosenBow categories accessories accessoryTypes presets
            |> updateCopies identity
            |> updateLabels
            |> updateTypes identity BowCategory
            |> updateTypes identity AccessoryType
            |> updateBowNames
    , rounds = roundCounts
    , formats = formatCounts
    , arrows = arrowCounts
    , parts = partCounts
    , singles = singleCounts
    , bows = bowCounts
    , categories = categoryCounts
    , accessories = accessoryCounts
    , accessoryTypes = accessoryTypeCounts
    , presets = presetCounts
    }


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
4.  Types of arrows and their parts.
5.  More than one type of arrows in a round.
6.  Sizes of targets.
7.  Numbered arrows.
8.  Colors of numbered arrows, and settings.
9.  Numbered arrows have only notes, without a description.
10. Bows and their accessories.
11. Presets of accessories.
12. Presets that more than one bow can have.

-}
formatVersion : Int
formatVersion =
    12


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
            List.filter ((/=) record.arrow) (arrowsUsed record)

        encodeArrow arrow =
            List.indexedMap Tuple.pair others
                |> List.filter (\( _, other ) -> other == arrow)
                |> List.map (\( index, _ ) -> ( "arrow", Encode.int index ))

        bows =
            List.filterMap identity (distinctBows (record.bow :: Scorecard.bows record.scorecard))

        encodeBow bow =
            List.indexedMap Tuple.pair bows
                |> List.filter (\( _, other ) -> Just other == bow)
                |> List.map (\( index, _ ) -> ( "bow", Encode.int index ))
    in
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
        , ( "tracksSingles", Encode.bool record.tracksSingles )
        , ( "otherArrows", Encode.list ArrowType.encode others )
        , ( "bows", Encode.list Bow.encodeShot bows )
        , ( "ends", Scorecard.encode encodeBow encodeArrow record.scorecard )
        , ( "currentEnd"
          , Encode.object
                (Scorecard.encodeRules record.rules
                    ++ encodeBow record.bow
                    ++ [ ( "positions", Scorecard.encodePlaced encodeArrow record.currentEnd ) ]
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
                Decode.map2 (\updated partType -> customPart updated part partType)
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
                    |> Decode.map (\withArrow -> withArrow ArrowType.standard True Nothing)
            )


{-| Ends that do not have their own rules.
-}
plainEndsDecoder : Rules -> Decoder Scorecard
plainEndsDecoder rules =
    Decode.list (Decode.map (End rules Nothing) (Scorecard.entriesDecoder (Decode.succeed ArrowType.standard)))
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
