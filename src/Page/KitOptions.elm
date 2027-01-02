module Page.KitOptions exposing (allBows, arrowOption, arrowsLink, bowName, bowNameAmong, bowOption, bowsLink, presetOption)

{-| To choose arrows, a bow and its accessories for a round.
-}

import Arrow.Type as ArrowType exposing (ArrowType)
import Bow
import Element exposing (Element, alignRight, column, fill, link, none, padding, spacing, text, width)
import Element.Region as Region
import Model exposing (Msg(..))
import Round exposing (Kind)
import Route
import Store exposing (Store)
import Ui


arrowsLink : Element Msg
arrowsLink =
    link [ alignRight, padding 12, Ui.font Ui.Accent, Region.description "Manage your arrows" ]
        { url = Route.arrowsUrl, label = text "Manage" }


bowsLink : Element Msg
bowsLink =
    link [ alignRight, padding 12, Ui.font Ui.Accent, Region.description "Manage your bows" ]
        { url = Route.bowsUrl, label = text "Manage" }


{-| If the bow in use was deleted since, or is not in the choices for another
reason, it can still be used. If it was only changed, the change has to be asked
for, since a round shows the bow as it was.
-}
bowOption : List (Maybe Bow.Shot) -> (Maybe String -> Msg) -> Maybe Bow.Shot -> Element Msg
bowOption known toMsg used =
    column [ width fill, spacing 8 ]
        [ Ui.option "Bow"
            (List.map
                (\bow ->
                    if Maybe.map .id bow == Maybe.map .id used then
                        Ui.choice True NoOp (bowName bow)

                    else
                        Ui.choice False (toMsg (Maybe.map .id bow)) (bowName bow)
                )
                known
            )
        , case used of
            Just bow ->
                if List.member used known then
                    none

                else if List.any (\other -> Maybe.map .id other == Just bow.id) known then
                    column [ width fill, spacing 8 ]
                        [ Ui.muted ("You changed " ++ bow.name ++ " since. This still uses " ++ Bow.toFullString bow ++ ".")
                        , Ui.button (toMsg (Just bow.id)) ("Use " ++ bow.name ++ " as it is now")
                        ]

                else
                    Ui.muted ("This uses " ++ Bow.toFullString bow ++ ", as it was before you changed or deleted it.")

            Nothing ->
                none
        ]


{-| To swap between the presets of the bow that the round allows.
-}
presetOption : Store -> Kind -> (Bow.Shot -> Msg) -> Maybe Bow.Shot -> Element Msg
presetOption store kind toMsg used =
    let
        presets =
            Maybe.map (Store.presetsFor store) used
                |> Maybe.withDefault []
                |> List.filter (.bow >> Just >> Round.allowsBow kind)
    in
    if List.isEmpty presets then
        none

    else
        column [ width fill, spacing 8 ]
            [ Ui.option "Accessories"
                (List.map (\{ name, bow, isOn } -> Ui.choice isOn (toMsg bow) name) presets)
            , Ui.muted <|
                case Maybe.withDefault [] (Maybe.map .accessories used) of
                    [] ->
                        "Nothing attached"

                    attached ->
                        "With " ++ String.join ", " (List.map .name attached)
            ]


bowName : Maybe Bow.Shot -> String
bowName =
    Maybe.map .name >> Maybe.withDefault "No bow"


{-| The name is not enough if the bow was changed during the round.
-}
bowNameAmong : List (Maybe Bow.Shot) -> Maybe Bow.Shot -> String
bowNameAmong others used =
    case used of
        Just bow ->
            if List.any (\other -> other /= used && Maybe.map .id other == Just bow.id) others then
                Bow.toFullString bow

            else
                bow.name

        Nothing ->
            bowName used


{-| All bows, and the choice to not use one.
-}
allBows : Store -> List (Maybe Bow.Shot)
allBows store =
    List.map (\{ id } -> Store.bowFor store (Just id)) (Store.bowChoices store) ++ [ Nothing ]


{-| If the arrows in use were changed or deleted since, they are not among the
choices but can still be used.
-}
arrowOption : List ArrowType -> (ArrowType -> Msg) -> ArrowType -> Element Msg
arrowOption known toMsg used =
    column [ width fill, spacing 8 ]
        [ Ui.option "Arrows"
            (List.map (\arrow -> Ui.choice (arrow == used) (toMsg arrow) (ArrowType.toString arrow)) known)
        , if List.member used known then
            none

          else
            Ui.muted ("This round uses " ++ ArrowType.toString used ++ ", as it was before you changed or deleted it.")
        ]
