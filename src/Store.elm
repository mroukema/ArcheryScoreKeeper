module Store exposing (CustomAccessory, CustomArrow, CustomBow, CustomFormat, CustomPart, CustomPreset, CustomSingle, CustomType, ShotResult, Store, TypeOf(..), accessoryChoices, addSingles, arrowChoices, attach, attached, bowChoices, bowFor, bowsWithPreset, customPart, defaultArrow, empty, lastFreeRules, newestFirst, ownTypes, partTypes, presetChoices, presetsFor, removeAccessory, removeBow, removePart, removePreset, removeSingle, removeType, results, saveAccessory, saveBow, savePart, savePreset, saveSingle, saveType, singlesFor, singlesOf, typesOf, updateBowNames, updateCopies, updateLabels, updateTypes)

{-| Everything the app keeps: the rounds that were shot, the prescribed rounds and the
kit of the user, and the settings.
-}

import Arrow.Part as ArrowPart exposing (Part, PartType)
import Arrow.Single as SingleArrow exposing (SingleArrow, Tag)
import Arrow.Type as ArrowType exposing (ArrowType)
import Bow exposing (Bow)
import Bow.Accessory as Accessory exposing (Accessory)
import Dict exposing (Dict)
import Round exposing (Kind(..), Record)
import Round.Format exposing (Format)
import Round.Scorecard as Scorecard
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


empty : Store
empty =
    Store Dict.empty Dict.empty Dict.empty Nothing Dict.empty Dict.empty True Units.Mixed Dict.empty Nothing Dict.empty Dict.empty Dict.empty Dict.empty



-- Rounds


newestFirst : Store -> List Record
newestFirst store =
    Dict.values store.rounds
        |> List.sortBy (\{ started } -> negate (Maybe.withDefault 0 (Maybe.map Time.posixToMillis started)))


{-| What the last free shoot was shot on, to start the next one with.
-}
lastFreeRules : Store -> Rules
lastFreeRules store =
    newestFirst store
        |> List.filter (\record -> record.kind == Free)
        |> List.head
        |> Maybe.map .rules
        |> Maybe.withDefault Target.defaultRules



-- Arrows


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



-- Numbered arrows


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



-- Types of parts of arrows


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



-- Bows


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
    { store | rounds = Dict.map (\_ -> Round.mapBows update) store.rounds }



-- Accessories


{-| By name.
-}
accessoryChoices : Store -> List CustomAccessory
accessoryChoices store =
    List.sortBy (.accessory >> .name >> String.toLower) (Dict.values store.accessories)


{-| The accessories with these ids, without deleted ones.
-}
attached : Store -> List String -> List Accessory.Shot
attached store ids =
    accessoryChoices store
        |> List.filter (\item -> List.member item.id ids)
        |> List.map (\item -> Accessory.toShot item.id item.accessory)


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


{-| Rounds keep their copy as it is.
-}
saveAccessory : CustomAccessory -> Store -> Store
saveAccessory item store =
    { store | accessories = Dict.insert item.id item store.accessories }


removeAccessory : String -> Store -> Store
removeAccessory id store =
    { store | accessories = Dict.remove id store.accessories }



-- Presets


{-| By name.
-}
presetChoices : Store -> List CustomPreset
presetChoices store =
    List.sortBy (.preset >> .name >> String.toLower) (Dict.values store.presets)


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



-- Categories of bows and types of accessories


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
                    Round.mapBows inBow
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



-- Changes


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
