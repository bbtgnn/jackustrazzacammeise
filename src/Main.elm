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
import Html exposing (Html)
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
    | TableMsg TableDriver.Msg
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
    , table = TableMsg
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

        TableMsg tableMsg ->
            -- drive only runs AtTable; Over projections are not table TEA.
            TableDriver.drive model tableMsg TableMsg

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
        , case Screen.query model.screen of
            Screen.AtLobby lobby ->
                Sub.map LobbyMsg (Lobby.subscriptions lobby)

            Screen.AtTable (Screen.Local localModel) ->
                Sub.map (TableMsg << TableDriver.Local) (LocalTable.subscriptions localModel)

            Screen.AtTable (Screen.Host hostModel) ->
                Sub.batch
                    [ Sub.map (TableMsg << TableDriver.Host) (HostTable.subscriptions hostModel)
                    , Time.every 1000 HostHeartbeat
                    ]

            Screen.AtTable (Screen.Guest guestModel) ->
                Sub.map (TableMsg << TableDriver.Guest) (GuestTable.subscriptions guestModel)

            _ ->
                Sub.none
        ]


view : Model -> Html Msg
view model =
    case Screen.query model.screen of
        Screen.AtSetup setup0 ->
            Setup.view SetupMsg setup0

        Screen.AtLobby lobby ->
            Lobby.view LobbyMsg lobby

        Screen.AtTable play ->
            TableDriver.view model
                { toMsg = TableMsg
                , setSpeed = SetSpeed
                , setAuto = SetAuto
                , quitToSetup = QuitToSetup
                , leaveTable = LeaveTable
                , guestRequestPause = GuestRequestPause
                , motionMsg = MotionMsg
                }
                play

        Screen.AtOver overModel ->
            Over.view
                { toMsg = OverMsg
                , motionMsg = MotionMsg
                , motion = model.env.motion
                , reducedMotion = model.env.reducedMotion
                , settingsTk = model.env.settings.tk
                }
                overModel
