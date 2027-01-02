module Round exposing (Kind(..), Record, Spot, allowsArrow, allowsBow, arrowLimit, arrowProblems, arrowsAreOpen, arrowsCanMix, arrowsUsed, bowProblems, bowsUsed, distanceIsOpen, distinctBows, isComplete, longestName, mapBows, new, nextEnd, nextRules, savedEnd, setDistance, setSize, shownArrows, shownBows, sizeIsOpen, spotOf, spots, useBowForAll, useForAll)

{-| A round that is being shot or was shot, and what its kind allows.
-}

import Arrow.Rules as ArrowRules
import Arrow.Single as SingleArrow exposing (Tag)
import Arrow.Type as ArrowType exposing (ArrowType, Placed)
import Bow
import Bow.Rules as BowRules
import Dict
import Distance exposing (Distance)
import Round.Format as Format exposing (Format, Stage)
import Round.Scorecard as Scorecard exposing (End, Scorecard)
import Target exposing (Face, Rules)
import Time exposing (Posix)


{-| `rules` and `currentEnd` are of the end being shot. Rounds from before the
app kept the date have no `started`. `updated` tells which copy of a round is
the latest when importing. `arrow` is for the arrows still to be shot. The
ones that were shot have their own, so types can be mixed. All are copies, so
that later changes do not affect the round. With `tracksSingles` the numbers of
arrows are filled in, if they have them. `bow` and `note` are for the end being shot.
`roundNote` is about the whole round. `name` is empty unless the shooter renamed it. What it was started as is always
in `kind`.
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
    , note : String
    , name : String
    , roundNote : String
    }


{-| A free shoot has any number of ends, of any number of arrows, on any target.
A prescribed round keeps its own copy of the format, so changing or deleting the
format later does not affect it.
-}
type Kind
    = Free
    | Prescribed Format


longestName : Int
longestName =
    40


mapBows : (Bow.Shot -> Bow.Shot) -> Record -> Record
mapBows change record =
    { record
        | bow = Maybe.map change record.bow
        , scorecard = Scorecard.mapBows (Maybe.map change) record.scorecard
    }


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
    , note = ""
    , name = ""
    , roundNote = ""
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


{-| A target of a size at a distance.
-}
type alias Spot =
    { face : Face
    , distance : Maybe Distance
    , size : Maybe Float
    }


{-| The number of the end being shot.
-}
nextEnd : Record -> Int
nextEnd record =
    Dict.size record.scorecard + 1


{-| A saved end and where its arrows are, if it can be changed.
-}
savedEnd : Int -> Record -> Maybe ( End, List ArrowType.Placed )
savedEnd endNumber record =
    Dict.get endNumber record.scorecard
        |> Maybe.andThen (\end -> Maybe.map (Tuple.pair end) (Scorecard.placed end))


{-| The ends on this target are scored again. A prescribed size stays as it is.
-}
setSize : Kind -> Face -> Float -> Int -> End -> End
setSize kind face size endNumber end =
    let
        rules =
            end.rules
    in
    if rules.face == face && sizeIsOpen kind endNumber then
        Scorecard.withRules { rules | size = Just size } end

    else
        end


{-| A prescribed distance stays as it is.
-}
setDistance : Kind -> Distance -> Int -> End -> End
setDistance kind distance endNumber end =
    let
        rules =
            end.rules
    in
    if distanceIsOpen kind endNumber then
        { end | rules = { rules | distance = Just distance } }

    else
        end


spotOf : Rules -> Spot
spotOf { face, distance, size } =
    { face = face, distance = distance, size = size }


{-| What the saved ends were shot on, each only once.
-}
spots : Record -> List Spot
spots record =
    Dict.values record.scorecard
        |> List.map (.rules >> spotOf)
        |> List.foldl
            (\spot found ->
                if List.member spot found then
                    found

                else
                    found ++ [ spot ]
            )
            []


{-| The types of arrows in the round, with the one for the next arrows unless
the round is done. By name, so that the buttons for them stay in place.
-}
shownArrows : Bool -> Record -> List ArrowType
shownArrows done record =
    let
        used =
            arrowsUsed record
    in
    List.sortBy (.name >> String.toLower) <|
        if List.isEmpty used || not (done || List.member record.arrow used) then
            used ++ [ record.arrow ]

        else
            used


{-| The bows of the round, with the one for the next end unless the round is done.
-}
shownBows : Bool -> Record -> List (Maybe Bow.Shot)
shownBows done record =
    let
        used =
            bowsUsed record
    in
    if done || List.member record.bow used then
        used

    else
        used ++ [ record.bow ]
