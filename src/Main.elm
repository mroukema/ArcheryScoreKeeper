module Main exposing (main)

import Browser
import Browser.Events exposing (onResize)
import Dict
import Element exposing (Element, el, fill, height, htmlAttribute, none, width)
import Element.Font as Font
import Html exposing (Html)
import Html.Attributes as HtmlAttr
import Json.Decode as Decode
import Model exposing (Model, Msg(..), Page(..))
import Page.Arrows
import Page.BuildRound
import Page.Equipment as EquipmentPage
import Page.FinishedRounds
import Page.Home
import Page.Layout as Layout
import Page.Menu
import Page.NewRound
import Page.NumberedArrows as NumberedPage
import Page.Round
import Page.Settings
import Ports
import Round.CurrentEnd as CurrentEnd
import Route
import Store
import Store.Codec as Codec
import Task
import Time
import Ui
import Ui.Theme as Theme
import Update



-- Init


main : Program Flags Model Msg
main =
    Browser.element
        { init = init
        , subscriptions = subscriptions
        , update = Update.update
        , view = view
        }


{-| `saved` is the stored rounds, `legacy` what earlier versions of the app
stored. `page` is the part of the address from the # on.
-}
type alias Flags =
    { saved : Maybe String
    , legacy : Maybe String
    , theme : Maybe String
    , page : String
    , menu : Bool
    , now : Int
    }


init : Flags -> ( Model, Cmd Msg )
init flags =
    let
        now =
            Time.millisToPosix flags.now

        empty =
            { viewport = Nothing
            , now = now
            , zone = Time.utc
            , store = Store.empty
            , page = Home
            , menu = flags.menu
            , arrow = Nothing
            , bow = Nothing
            , confirming = Nothing
            , imported = Nothing
            , unreadable = Nothing
            , saveFailed = False
            , theme = Theme.fromId (Maybe.withDefault "" flags.theme)
            }

        ( model, cmd ) =
            case ( Maybe.map Codec.decode flags.saved, flags.saved ) of
                ( Just (Ok store), _ ) ->
                    ( { empty | store = store }, Cmd.none )

                ( Just (Err _), Just saved ) ->
                    ( { empty | unreadable = Just saved }, Ports.keepUnreadable saved )

                _ ->
                    case Maybe.andThen (Codec.fromLegacy now) flags.legacy of
                        Just record ->
                            Update.saveRecord record empty

                        Nothing ->
                            ( empty, Cmd.none )
    in
    ( Model.openPage flags.page model
    , Cmd.batch [ cmd, Update.getViewport, Task.perform GotZone Time.here ]
    )



-- Subscriptions


subscriptions : Model -> Sub Msg
subscriptions model =
    Sub.batch
        [ onResize WindowResize
        , Time.every 10000 Ticked
        , Ports.pageChanged PageChanged
        , Ports.menuChanged MenuChanged
        , if model.menu then
            Browser.Events.onKeyDown (Decode.field "key" Decode.string |> Decode.andThen closesMenu)

          else
            Sub.none
        , Ports.roundsChanged RoundsChanged
        , Ports.themeChanged ThemeChanged
        , Ports.saveFailed (\_ -> SaveFailed)
        , Ports.pickedFile PickedFile
        , case model.page of
            RoundPage { currentEnd } ->
                Sub.map CurrentEndMsg (CurrentEnd.subscriptions currentEnd)

            _ ->
                Sub.none
        ]


closesMenu : String -> Decode.Decoder Msg
closesMenu key =
    if key == "Escape" then
        Decode.succeed ClosedMenu

    else
        Decode.fail "Another key"



-- View


view : Model -> Html Msg
view model =
    Element.layout
        [ Ui.background Ui.Page
        , Ui.font Ui.Ink
        , Font.size 16
        , Font.family [ Font.typeface "system-ui", Font.typeface "-apple-system", Font.typeface "Segoe UI", Font.typeface "Roboto", Font.sansSerif ]
        , if model.menu then
            Element.inFront (Page.Menu.view model)

          else
            width fill
        ]
    <|
        case model.viewport of
            Nothing ->
                none

            Just { viewport } ->
                let
                    screen =
                        { width = floor viewport.width, height = floor viewport.height }
                in
                el
                    (width fill
                        :: (if model.menu then
                                -- Keyboards and screen readers then stay in the menu.
                                [ htmlAttribute (HtmlAttr.attribute "inert" "") ]

                            else
                                []
                           )
                    )
                <|
                    case ( model.page, Model.currentRound model ) of
                        ( _, Just ( open, record ) ) ->
                            Page.Round.view screen model open record

                        ( NewRound, _ ) ->
                            Page.NewRound.view model

                        ( BuildPage draft, _ ) ->
                            Page.BuildRound.view model draft

                        ( ArrowsPage forms, _ ) ->
                            Page.Arrows.view model forms

                        ( NumberedPage page, _ ) ->
                            numberedPage model page

                        ( EquipmentPage page, _ ) ->
                            equipmentPage model page

                        ( SettingsPage, _ ) ->
                            Page.Settings.view model

                        ( FinishedRounds, _ ) ->
                            Page.FinishedRounds.view model

                        _ ->
                            Page.Home.view model


equipmentPage : Model -> EquipmentPage.Model -> Element Msg
equipmentPage model page =
    Layout.narrowPage
        ([ Layout.backLink Route.homeUrl "Home"
         , Layout.title <|
            case page.section of
                EquipmentPage.Bows ->
                    "Your bows"

                EquipmentPage.Accessories ->
                    "Your accessories"
         , Layout.saveWarning model
         ]
            ++ EquipmentPage.view
                { changed = ChangedEquipment
                , saved = SavedBow
                , deleted = DeletedBow
                , choseDefault = ChoseDefaultBow
                , chosePreset = AttachedPreset
                , savedType = SavedType
                , deletedType = DeletedType
                , savedAccessory = SavedAccessory
                , deletedAccessory = DeletedAccessory
                , savedPreset = SavedPreset
                , deletedPreset = DeletedPreset
                }
                model.store
                page
        )


numberedPage : Model -> NumberedPage.Model -> Element Msg
numberedPage model page =
    Layout.narrowPage <|
        case Dict.get page.set model.store.arrows of
            Just custom ->
                [ Layout.backLink Route.arrowsUrl "Your arrows"
                , Layout.title custom.arrow.name
                , Layout.saveWarning model
                ]
                    ++ NumberedPage.view
                        { changed = ChangedNumbered
                        , addedMany = AddedSingles
                        , saved = SavedSingle
                        , deleted = DeletedSingle
                        }
                        model.store
                        custom
                        page

            Nothing ->
                [ Layout.backLink Route.arrowsUrl "Your arrows"
                , Ui.muted "These arrows were deleted."
                ]
