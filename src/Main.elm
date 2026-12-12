module Main exposing (Msg(..), init, main, update, view)

{-| Thin shell: Browser.element + Msg tags + subscriptions + view wiring.
Root I/O policy lives in App.Route.
-}

import Anim.Engine.Transition as Transition
import App.Env as Env exposing (Env)
import App.Route as Route
import App.Screen as Screen
import App.TableDriver as TableDriver
import Browser
import Html exposing (Html, text)
import Json.Decode as Decode
import Page.Lobby as Lobby
import Page.Over as Over
import Page.Setup as Setup
import Page.Table.Guest as GuestTable
import Page.Table.Host as HostTable
import Page.Table.Local as LocalTable
import Ports
import Settings exposing (Speed)
import Task
import Time


type alias Flags =
    { reducedMotion : Bool
    }


main : Program Flags Model Msg
main =
    Browser.element
        { init = init
        , update = update
        , view = view
        , subscriptions = subscriptions
        }


type alias Model =
    { env : Env
    , screen : Screen.Screen
    }


type Msg
    = SetupMsg Setup.Msg
    | LobbyMsg Lobby.Msg
    | LocalMsg LocalTable.Msg
    | HostMsg HostTable.Msg
    | GuestMsg GuestTable.Msg
    | OverMsg Over.Msg
    | SettingsLoaded Decode.Value
    | GotSeed Time.Posix
    | SetSpeed Speed
    | SetAuto Bool
    | QuitToSetup
    | LeaveTable
    | GuestRequestPause
    | HostHeartbeat Time.Posix
    | PeerMsg Decode.Value
    | HostGoneCheck Int
    | MotionMsg Transition.AnimMsg


msgs : Route.Msgs Msg
msgs =
    { setup = SetupMsg
    , lobby = LobbyMsg
    , local = LocalMsg
    , host = HostMsg
    , guest = GuestMsg
    , over = OverMsg
    , hostGoneCheck = HostGoneCheck
    }


init : Flags -> ( Model, Cmd Msg )
init flags =
    ( { env = Env.init flags.reducedMotion
      , screen = Screen.setup Setup.init
      }
    , Cmd.batch
        [ Ports.settingsLoad ()
        , Task.perform GotSeed Time.now
        ]
    )


update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    case msg of
        SetupMsg setupMsg ->
            Route.handleSetup msgs setupMsg model

        LobbyMsg lobbyMsg ->
            Route.handleLobby msgs lobbyMsg model

        LocalMsg localMsg ->
            -- Screen.local also reads Over payloads; only drive Table TEA on Table.
            TableDriver.driveLocal model localMsg LocalMsg

        HostMsg hostMsg ->
            TableDriver.driveHost model hostMsg HostMsg

        GuestMsg guestMsg ->
            TableDriver.driveGuest model guestMsg GuestMsg

        OverMsg overMsg ->
            Route.handleOver msgs overMsg model

        SettingsLoaded value ->
            Route.settingsLoaded value model

        GotSeed posix ->
            Route.gotSeed posix model

        SetSpeed speed ->
            Route.setSpeed speed model

        SetAuto auto ->
            Route.setAuto auto model msgs

        QuitToSetup ->
            Route.quitToSetup model

        LeaveTable ->
            Route.leaveOnline model msgs

        GuestRequestPause ->
            Route.guestRequestPause model msgs

        HostHeartbeat posix ->
            Route.hostHeartbeat posix model msgs

        PeerMsg value ->
            Route.handlePeer msgs value model

        HostGoneCheck token ->
            Route.hostGoneCheck token model msgs

        MotionMsg animMsg ->
            Route.motionMsg animMsg model


subscriptions : Model -> Sub Msg
subscriptions model =
    Sub.batch
        [ Ports.peerSub PeerMsg
        , Ports.settingsLoaded SettingsLoaded
        , case Screen.lobby model.screen of
            Just lobby ->
                Sub.map LobbyMsg (Lobby.subscriptions lobby)

            Nothing ->
                Sub.none
        , if Screen.isTable model.screen then
            case Screen.local model.screen of
                Just localModel ->
                    Sub.map LocalMsg (LocalTable.subscriptions localModel)

                Nothing ->
                    case Screen.host model.screen of
                        Just hostModel ->
                            Sub.map HostMsg (HostTable.subscriptions hostModel)

                        Nothing ->
                            case Screen.guest model.screen of
                                Just guestModel ->
                                    Sub.map GuestMsg (GuestTable.subscriptions guestModel)

                                Nothing ->
                                    Sub.none

          else
            Sub.none
        , if Screen.isHostPlay model.screen then
            Time.every 1000 HostHeartbeat

          else
            Sub.none
        ]


view : Model -> Html Msg
view model =
    if Screen.isSetup model.screen then
        case Screen.setupModel model.screen of
            Just setup0 ->
                Setup.view SetupMsg setup0

            Nothing ->
                text ""

    else if Screen.isLobby model.screen then
        case Screen.lobby model.screen of
            Just lobby ->
                Lobby.view LobbyMsg lobby

            Nothing ->
                text ""

    else if Screen.isTable model.screen then
        case Screen.guest model.screen of
            Just guestModel ->
                TableDriver.viewGuest model GuestMsg SetAuto LeaveTable GuestRequestPause MotionMsg guestModel

            Nothing ->
                case Screen.local model.screen of
                    Just localModel ->
                        TableDriver.viewLocal model LocalMsg SetSpeed SetAuto QuitToSetup MotionMsg localModel

                    Nothing ->
                        case Screen.host model.screen of
                            Just hostModel ->
                                TableDriver.viewHost model HostMsg SetSpeed SetAuto LeaveTable MotionMsg hostModel

                            Nothing ->
                                text ""

    else if Screen.isOver model.screen then
        case Screen.over model.screen of
            Just overModel ->
                Over.view
                    { toMsg = OverMsg
                    , motionMsg = MotionMsg
                    , motion = model.env.motion
                    , reducedMotion = model.env.reducedMotion
                    , settingsTk = model.env.settings.tk
                    }
                    overModel

            Nothing ->
                text ""

    else
        text ""
