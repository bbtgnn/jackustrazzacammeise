module Main exposing (Msg(..), init, main, update, view)

{-| Thin shell: Browser.element + Env/Screen routing + port subscriptions.
-}

import Anim.Engine.Transition as Transition
import Browser
import Env exposing (Env)
import Html exposing (Html, text)
import Json.Decode as Decode
import Local.Settings as Settings exposing (Speed(..))
import Online.Guest as OnlineGuest
import Online.GuestOut as GuestOut
import Online.HostOut as HostOut
import Online.Protocol as Protocol
import Page.Lobby as Lobby
import Page.Over as Over
import Page.Route as Route
import Page.Setup as Setup
import Page.Sync as Sync
import Page.Table.Guest as GuestTable
import Page.Table.Host as HostTable
import Page.Table.Local as LocalTable
import Ports
import Screen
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
    | SetTk Speed
    | SetAuto Bool
    | SetSound Bool
    | QuitToSetup
    | LeaveTable
    | GuestRequestPause
    | HostHeartbeat Time.Posix
    | PeerMsg Decode.Value
    | HostGoneCheck Int
    | MediaIgnored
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
            if not (Screen.isTable model.screen) then
                ( model, Cmd.none )

            else
                case Screen.local model.screen of
                    Just local0 ->
                        let
                            ( local1, cmd ) =
                                LocalTable.update localMsg (Sync.localConfig model) local0
                        in
                        Sync.applyLocal model (Just local0) local1 cmd LocalMsg

                    Nothing ->
                        ( model, Cmd.none )

        HostMsg hostMsg ->
            if not (Screen.isTable model.screen) then
                ( model, Cmd.none )

            else
                case Screen.host model.screen of
                    Just host0 ->
                        let
                            ( host1, cmd ) =
                                HostTable.update hostMsg (Sync.hostConfig model) host0
                        in
                        Sync.applyHost model (Just host0) host1 cmd HostMsg

                    Nothing ->
                        ( model, Cmd.none )

        GuestMsg guestMsg ->
            if not (Screen.isTable model.screen) then
                ( model, Cmd.none )

            else
                case Screen.guest model.screen of
                    Just guest0 ->
                        let
                            ( guest1, cmd ) =
                                GuestTable.update guestMsg (Sync.guestConfig model) guest0
                        in
                        Sync.applyGuest model (Just guest0) guest1 cmd GuestMsg

                    Nothing ->
                        ( model, Cmd.none )

        OverMsg overMsg ->
            Route.handleOver msgs overMsg model

        SettingsLoaded value ->
            case Decode.decodeValue Settings.decoder value of
                Ok s ->
                    let
                        env =
                            model.env

                        settings =
                            Settings.clampRoster (List.length s.players) s
                    in
                    ( { model
                        | env = { env | settings = settings }
                        , screen =
                            case Screen.setupModel model.screen of
                                Just setup0 ->
                                    Screen.setup
                                        { setup0
                                            | settings = settings
                                            , mode =
                                                if s.mode == "online" then
                                                    Setup.Online

                                                else
                                                    Setup.Local
                                        }

                                Nothing ->
                                    model.screen
                      }
                    , Cmd.none
                    )

                Err _ ->
                    ( model, Cmd.none )

        GotSeed posix ->
            let
                env =
                    model.env
            in
            ( { model | env = { env | seed = Time.posixToMillis posix } }, Cmd.none )

        SetSpeed speed ->
            persist (mapSettings (\s -> { s | speed = speed }) model)

        SetTk tk ->
            persist (mapSettings (\s -> { s | tk = tk }) model)

        SetSound sound ->
            persist (mapSettings (\s -> { s | sound = sound }) model)

        SetAuto auto ->
            Sync.setAuto auto model LocalMsg HostMsg

        QuitToSetup ->
            ( { model
                | screen =
                    Screen.quit { mode = Setup.Local, settings = model.env.settings } model.screen
                        |> Maybe.withDefault (Screen.setup { mode = Setup.Local, settings = model.env.settings })
              }
            , Cmd.none
            )

        LeaveTable ->
            Route.leaveOnline model msgs

        GuestRequestPause ->
            case Screen.guest model.screen of
                Just guest0 ->
                    let
                        ( m2, cmd ) =
                            Sync.applyGuest model (Just guest0) { guest0 | menuOpen = False } Cmd.none GuestMsg
                    in
                    ( m2, Cmd.batch [ cmd, Ports.peerCmd (OnlineGuest.encodeEmitAct Protocol.Pause) ] )

                Nothing ->
                    ( model, Cmd.none )

        HostHeartbeat posix ->
            case Screen.host model.screen of
                Just host0 ->
                    case HostOut.heartbeat (Sync.hostConfig model) (toFloat (Time.posixToMillis posix)) host0 of
                        Just ( host1, cmd ) ->
                            Sync.applyHost model (Just host0) host1 cmd HostMsg

                        Nothing ->
                            ( model, Cmd.none )

                Nothing ->
                    ( model, Cmd.none )

        PeerMsg value ->
            Route.handlePeer msgs value model

        HostGoneCheck token ->
            case Screen.guest model.screen of
                Just guest0 ->
                    case GuestOut.checkHostGone model.env.settings model.env.seed token guest0 of
                        GuestOut.Stay g1 gcmd extra ->
                            let
                                ( m2, cmd ) =
                                    Sync.applyGuest model (Just guest0) g1 gcmd GuestMsg
                            in
                            ( m2, Cmd.batch [ cmd, extra ] )

                        GuestOut.ToLobby lobby ->
                            ( { model
                                | screen =
                                    Screen.enterLobby lobby model.screen
                                        |> Maybe.withDefault
                                            (Screen.setup Setup.init
                                                |> Screen.enterLobby lobby
                                                |> Maybe.withDefault (Screen.setup Setup.init)
                                            )
                              }
                            , Cmd.none
                            )

                Nothing ->
                    ( model, Cmd.none )

        MediaIgnored ->
            ( model, Cmd.none )

        MotionMsg animMsg ->
            let
                env =
                    model.env

                ( motion, _ ) =
                    Transition.update animMsg env.motion
            in
            ( { model | env = { env | motion = motion } }, Cmd.none )


mapSettings : (Settings.Settings -> Settings.Settings) -> Model -> Model
mapSettings f model =
    let
        env =
            model.env
    in
    { model | env = { env | settings = f env.settings } }


persist : Model -> ( Model, Cmd Msg )
persist model =
    ( model, Ports.settingsSave (Settings.encode model.env.settings) )


subscriptions : Model -> Sub Msg
subscriptions model =
    Sub.batch
        [ Ports.peerSub PeerMsg
        , Ports.mediaSub (\_ -> MediaIgnored)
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
                GuestTable.view (Sync.guestViewConfig model GuestMsg SetAuto LeaveTable GuestRequestPause MotionMsg) guestModel

            Nothing ->
                case Screen.local model.screen of
                    Just localModel ->
                        LocalTable.view (Sync.localViewConfig model LocalMsg SetSpeed SetAuto QuitToSetup MotionMsg) localModel

                    Nothing ->
                        case Screen.host model.screen of
                            Just hostModel ->
                                HostTable.view (Sync.hostViewConfig model HostMsg SetSpeed SetAuto LeaveTable MotionMsg) hostModel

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
