module Store.Merge exposing (Merged, merge)

{-| To add what is in a file to what is already here.
-}

import Dict exposing (Dict)
import Store exposing (Store, TypeOf(..))
import Time exposing (Posix)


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
            |> Store.updateCopies identity
            |> Store.updateLabels
            |> Store.updateTypes identity BowCategory
            |> Store.updateTypes identity AccessoryType
            |> Store.updateBowNames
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
