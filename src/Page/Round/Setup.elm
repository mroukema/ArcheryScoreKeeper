module Page.Round.Setup exposing (bowIsOpen, noSize, view)

{-| To change what a round is shot on and with, between ends.
-}

import Dict
import Distance
import Element exposing (Element, column, fill, none, spacing, width)
import Model exposing (Msg(..), OpenRound, Setup)
import Page.KitOptions as KitOptions
import Page.Settings
import Round exposing (Kind(..), Record)
import Store exposing (Store)
import Target exposing (Face)
import Ui
import Ui.DistanceField as DistanceField
import Ui.SizeField as SizeField


{-| To change what the end on the target is shot on. A prescribed round may
leave only some of it.
-}
view : Store -> OpenRound -> Record -> Setup -> Element Msg
view store open record typed =
    let
        rules =
            open.rules

        distanceOpen =
            Round.distanceIsOpen record.kind (Model.shownEnd open record)

        sizeOpen =
            Round.sizeIsOpen record.kind (Model.shownEnd open record)

        otherSizes =
            Dict.filter (\endNumber end -> end.rules.face == rules.face && Round.sizeIsOpen record.kind endNumber && end.rules.size /= rules.size) record.scorecard

        others =
            Dict.filter (\endNumber end -> Round.distanceIsOpen record.kind endNumber && end.rules.distance /= rules.distance) record.scorecard
    in
    Ui.card [ spacing 16 ]
        [ if record.kind == Free then
            Ui.option "Target"
                (List.map
                    (\face -> Ui.choice (rules.face == face) (ChoseRules (Target.changeFace face rules)) (Target.faceName face))
                    Target.faces
                )

          else
            none
        , if sizeOpen then
            SizeField.view TypedSize
                (if rules.size == Nothing then
                    noSize rules.face

                 else
                    "This decides how large your arrows are on the target, and so which lines they touch."
                )
                rules.face
                typed.size

          else
            none
        , if distanceOpen then
            DistanceField.view TypedDistance typed.distance

          else
            none
        , if record.kind == Free then
            Ui.lineOptions ChoseRules rules

          else
            none
        , if not (distanceOpen || sizeOpen) then
            none

          else if open.editing == Nothing then
            Ui.muted "This is used for the current end and the ones after it."

          else
            Ui.muted "This is used only for the end you are editing."
        , case ( open.editing, rules.size, Dict.isEmpty otherSizes ) of
            ( Nothing, Just size, False ) ->
                column [ width fill, spacing 8 ]
                    [ Ui.button (UsedSizeForAll size) ("Use " ++ Target.sizeToString size ++ " for earlier ends too")
                    , Ui.muted "The earlier ends on this target are then scored again."
                    ]

            _ ->
                none
        , case ( open.editing, rules.distance, Dict.isEmpty others ) of
            ( Nothing, Just distance, False ) ->
                Ui.button (UsedDistanceForAll distance) ("Use " ++ Distance.toString distance ++ " for earlier ends too")

            _ ->
                none
        , if Round.arrowsAreOpen record && open.editing == Nothing then
            column [ width fill, spacing 8 ]
                [ KitOptions.arrowOption (List.filter (Round.allowsArrow record.kind) (Store.arrowChoices store)) ChoseArrow record.arrow
                , Ui.muted <|
                    if Round.arrowsCanMix record then
                        "This is used for the next arrows. To change one that you placed, tap its score."

                    else
                        "This round has to be shot with one type of arrows, so you cannot change them after the first end."
                , if List.any ((/=) record.arrow) (Round.arrowsUsed record) then
                    Ui.button UsedArrowForAll ("Use " ++ record.arrow.name ++ " for the whole round")

                  else
                    none
                ]

          else
            none
        , if bowIsOpen store open record then
            column [ width fill, spacing 8 ]
                [ KitOptions.bowOption (List.filter (Round.allowsBow record.kind) (KitOptions.allBows store)) ChoseBow open.bow
                , KitOptions.presetOption store record.kind ChosePreset open.bow
                , Ui.muted <|
                    if record.kind /= Free then
                        "A prescribed round is shot with one bow, so another bow is for the whole round. Changes to the same bow are for the current end and the ones after it."

                    else if open.editing == Nothing then
                        "This is used for the current end and the ones after it."

                    else
                        "This is used only for the end you are editing."
                , if open.editing == Nothing && List.any ((/=) open.bow) (Round.bowsUsed record) then
                    Ui.button UsedBowForAll ("Use " ++ String.replace "No bow" "no bow" (KitOptions.bowName open.bow) ++ " for earlier ends too")

                  else
                    none
                ]

          else
            none
        , if open.editing == Nothing && not (List.isEmpty (Model.numberedTypes store record)) then
            column [ width fill, spacing 12 ]
                [ Ui.option "Arrow numbers"
                    [ Ui.choice record.tracksSingles (ChoseTracking True) "Keep track"
                    , Ui.choice (not record.tracksSingles) (ChoseTracking False) "Not in this round"
                    ]
                , if record.tracksSingles then
                    Page.Settings.labelSwitch store

                  else
                    none
                ]

          else
            none
        ]


{-| A prescribed round is shot with one bow. In a free shoot each end can have its
own. There is nothing to choose without bows.
-}
bowIsOpen : Store -> OpenRound -> Record -> Bool
bowIsOpen store open record =
    not record.finished
        && (open.editing == Nothing || record.kind == Free)
        && not (Dict.isEmpty store.bows && open.bow == Nothing)


noSize : Face -> String
noSize face =
    "No size set. Lines are called as if it is " ++ Target.sizeToString (Target.assumedSize face) ++ "."
