module App.Route exposing
    ( Msgs
    , gotSeed
    , guestRequestPause
    , handleLobby
    , handleOver
    , handlePeer
    , handleSetup
    , hostGoneCheck
    , hostHeartbeat
    , leaveOnline
    , motionMsg
    , quitToSetup
    , setAuto
    , setSpeed
    , settingsLoaded
    )

{-| Root I/O + screen transition handlers. Main is Browser.element shell only.
-}

import Anim.Engine.Transition as Transition
import App.GuestLink as GuestLink
import App.HostLink as HostLink
import App.Screen as Screen exposing (Root)
import App.TableDriver as TableDriver
import Json.Decode as Decode
import Online.Connection as Conn exposing (Role(..))
import Online.GuestMirror as OnlineGuest
import Online.Presence as OnlinePresence
import Online.Protocol as Protocol
import Page.Lobby as Lobby
import Page.Over as Over
import Page.Setup as Setup
import Page.Table.Guest as GuestTable
import Page.Table.Host as HostTable
import Page.Table.Local as LocalTable
import Ports
import Settings exposing (Speed)
import Time


type alias Msgs msg =
    { setup : Setup.Msg -> msg
    , lobby : Lobby.Msg -> msg
    , local : LocalTable.Msg -> msg
    , host : HostTable.Msg -> msg
    , guest : GuestTable.Msg -> msg
    , over : Over.Msg -> msg
    , hostGoneCheck : Int -> msg
    }


handleSetup : Msgs msg -> Setup.Msg -> Root -> ( Root, Cmd msg )
handleSetup msgs setupMsg model =
    case Screen.setupModel model.screen of
        Nothing ->
            ( model, Cmd.none )

        Just setup0 ->
            let
                ( setup1, intent ) =
                    Setup.update setupMsg setup0

                env =
                    model.env

                model1 =
                    { model
                        | env = { env | settings = setup1.settings }
                        , screen = Screen.setup setup1
                    }
            in
            case intent of
                Setup.NoIntent ->
                    if isSettingsMsg setupMsg then
                        ( model1, Ports.settingsSave (Settings.encode model1.env.settings) )

                    else
                        ( model1, Cmd.none )

                Setup.RequestStartLocal ->
                    if setup1.mode /= Setup.Local then
                        ( model1, Cmd.none )

                    else
                        let
                            ( local1, effects ) =
                                LocalTable.begin (TableDriver.localConfig model1) model1.env.seed
                        in
                        TableDriver.applyLocal model1 Nothing local1 (LocalTable.effectsToCmd effects) msgs.local

                Setup.RequestEnterLobby ->
                    let
                        lobby =
                            Lobby.init { oname = model1.env.settings.oname, seed = model1.env.seed }

                        settings1 =
                            let
                                s =
                                    model1.env.settings
                            in
                            { s | mode = "online" }
                    in
                    case Screen.enterLobby lobby model1.screen of
                        Just screen ->
                            let
                                env1 =
                                    model1.env
                            in
                            ( { model1
                                | screen = screen
                                , env = { env1 | settings = settings1 }
                              }
                            , Ports.settingsSave (Settings.encode settings1)
                            )

                        Nothing ->
                            ( model1, Cmd.none )


handleLobby : Msgs msg -> Lobby.Msg -> Root -> ( Root, Cmd msg )
handleLobby msgs lobbyMsg model =
    case Screen.lobby model.screen of
        Nothing ->
            ( model, Cmd.none )

        Just lobby0 ->
            let
                ( lobby1, cmd, intent ) =
                    Lobby.update lobbyMsg lobby0

                env =
                    model.env

                model1 =
                    { model
                        | screen = Screen.mapLobby (\_ -> lobby1) model.screen
                        , env =
                            { env
                                | seed = lobby1.seed
                                , settings =
                                    let
                                        s =
                                            env.settings
                                    in
                                    { s | oname = lobby1.oname, mode = "online" }
                            }
                    }

                mapped =
                    Cmd.map msgs.lobby cmd
            in
            case intent of
                Lobby.Stay ->
                    case lobbyMsg of
                        Lobby.NameInput _ ->
                            ( model1, Cmd.batch [ mapped, Ports.settingsSave (Settings.encode model1.env.settings) ] )

                        Lobby.CreateTable ->
                            ( model1, Cmd.batch [ mapped, Ports.settingsSave (Settings.encode model1.env.settings) ] )

                        Lobby.JoinTable ->
                            ( model1, Cmd.batch [ mapped, Ports.settingsSave (Settings.encode model1.env.settings) ] )

                        _ ->
                            ( model1, mapped )

                Lobby.QuitToSetup ->
                    ( { model1 | screen = Screen.setup { mode = Setup.Local, settings = model1.env.settings } }, mapped )

                Lobby.StartOnlineMatch ->
                    case HostLink.beginFromLobby (TableDriver.hostConfig model1) lobby1 model1.env.settings of
                        Err status ->
                            if String.isEmpty status then
                                ( model1, mapped )

                            else
                                ( { model1
                                    | screen =
                                        Screen.mapLobby
                                            (\l ->
                                                let
                                                    p =
                                                        l.presence
                                                in
                                                { l | presence = { p | onlineStatus = status } }
                                            )
                                            model1.screen
                                  }
                                , mapped
                                )

                        Ok ( host0, hcmd ) ->
                            let
                                ( m2, acmd ) =
                                    TableDriver.applyHost model1 Nothing host0 hcmd msgs.host
                            in
                            ( m2, Cmd.batch [ mapped, acmd ] )


handleOver : Msgs msg -> Over.Msg -> Root -> ( Root, Cmd msg )
handleOver msgs overMsg model =
    case Screen.over model.screen of
        Nothing ->
            ( model, Cmd.none )

        Just over0 ->
            let
                ( over1, cmd, out ) =
                    Over.update overMsg over0

                model1 =
                    { model | screen = Screen.mapOver (\_ -> over1) model.screen }

                mapped =
                    Cmd.map msgs.over cmd
            in
            case out of
                Over.NoOut ->
                    ( model1, mapped )

                Over.QuitToSetup ->
                    ( { model1
                        | screen =
                            Screen.quit { mode = Setup.Local, settings = model1.env.settings } model1.screen
                                |> Maybe.withDefault (Screen.setup { mode = Setup.Local, settings = model1.env.settings })
                      }
                    , mapped
                    )

                Over.LeaveToLobby ->
                    leaveOnline model1 msgs

                Over.RequestRematch ->
                    case over1 of
                        Over.Local _ ->
                            let
                                ( local1, effects ) =
                                    LocalTable.begin (TableDriver.localConfig model1) model1.env.seed
                            in
                            case Screen.rematchLocal local1 model1.screen of
                                Just screen ->
                                    TableDriver.applyLocal { model1 | screen = screen } Nothing local1 (LocalTable.effectsToCmd effects) msgs.local

                                Nothing ->
                                    ( model1, mapped )

                        Over.Host hostResult ->
                            let
                                host0 =
                                    Over.hydrateHost hostResult

                                ( host1, hcmd ) =
                                    HostLink.rematch (TableDriver.hostConfig model1) model1.env.settings model1.env.seed host0
                            in
                            case Screen.rematchHost host1 model1.screen of
                                Just screen ->
                                    TableDriver.applyHost { model1 | screen = screen } (Just host0) host1 hcmd msgs.host

                                Nothing ->
                                    TableDriver.applyHost model1 (Just host0) host1 hcmd msgs.host

                        Over.Guest _ ->
                            ( model1, mapped )


handlePeer : Msgs msg -> Decode.Value -> Root -> ( Root, Cmd msg )
handlePeer msgs value model =
    if Screen.isLobby model.screen then
        case Decode.decodeValue (Decode.field "t" Decode.string) value of
            Ok "st" ->
                if isOnlineGuest model then
                    case Screen.lobby model.screen of
                        Just lobby ->
                            applyGuestLink msgs
                                model
                                (GuestLink.handlePeer (TableDriver.guestConfig model)
                                    model.env.settings
                                    model.env.seed
                                    msgs.hostGoneCheck
                                    value
                                    (let
                                        empty =
                                            GuestTable.emptyModel
                                     in
                                     { empty | presence = lobby.presence }
                                    )
                                )

                        Nothing ->
                            ( model, Cmd.none )

                else
                    handleLobby msgs (Lobby.PeerMsg value) model

            _ ->
                handleLobby msgs (Lobby.PeerMsg value) model

    else if Screen.isHostPlay model.screen then
        case Screen.host model.screen of
            Just host0 ->
                let
                    ( host1, cmd ) =
                        HostLink.handlePeer (TableDriver.hostConfig model) model.env.settings value host0
                in
                TableDriver.applyHost model (Just host0) host1 cmd msgs.host

            Nothing ->
                ( model, Cmd.none )

    else if Screen.isGuestPlay model.screen then
        case Screen.guest model.screen of
            Just guest0 ->
                applyGuestLink msgs
                    model
                    (GuestLink.handlePeer (TableDriver.guestConfig model)
                        model.env.settings
                        model.env.seed
                        msgs.hostGoneCheck
                        value
                        guest0
                    )

            Nothing ->
                ( model, Cmd.none )

    else if Screen.isOver model.screen then
        case Screen.over model.screen of
            Just (Over.Guest guestResult) ->
                let
                    guest0 =
                        Over.hydrateGuest guestResult
                in
                applyGuestLink msgs
                    model
                    (GuestLink.handlePeer (TableDriver.guestConfig model)
                        model.env.settings
                        model.env.seed
                        msgs.hostGoneCheck
                        value
                        guest0
                    )

            _ ->
                ( model, Cmd.none )

    else
        ( model, Cmd.none )


settingsLoaded : Decode.Value -> Root -> ( Root, Cmd msg )
settingsLoaded value model =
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


gotSeed : Time.Posix -> Root -> ( Root, Cmd msg )
gotSeed posix model =
    let
        env =
            model.env
    in
    ( { model | env = { env | seed = Time.posixToMillis posix } }, Cmd.none )


setSpeed : Speed -> Root -> ( Root, Cmd msg )
setSpeed speed model =
    persist (mapSettings (\s -> { s | speed = speed }) model)


setAuto : Bool -> Root -> Msgs msg -> ( Root, Cmd msg )
setAuto auto model msgs =
    TableDriver.setAuto auto model msgs.local msgs.host


quitToSetup : Root -> ( Root, Cmd msg )
quitToSetup model =
    ( { model
        | screen =
            Screen.quit { mode = Setup.Local, settings = model.env.settings } model.screen
                |> Maybe.withDefault (Screen.setup { mode = Setup.Local, settings = model.env.settings })
      }
    , Cmd.none
    )


guestRequestPause : Root -> Msgs msg -> ( Root, Cmd msg )
guestRequestPause model msgs =
    case Screen.guest model.screen of
        Just guest0 ->
            let
                ( m2, cmd ) =
                    TableDriver.applyGuest model (Just guest0) { guest0 | menuOpen = False } Cmd.none msgs.guest
            in
            ( m2, Cmd.batch [ cmd, Ports.peerCmd (OnlineGuest.encodeEmitAct Protocol.Pause) ] )

        Nothing ->
            ( model, Cmd.none )


hostHeartbeat : Time.Posix -> Root -> Msgs msg -> ( Root, Cmd msg )
hostHeartbeat posix model msgs =
    case Screen.host model.screen of
        Just host0 ->
            case HostLink.heartbeat (TableDriver.hostConfig model) (toFloat (Time.posixToMillis posix)) host0 of
                Just ( host1, cmd ) ->
                    TableDriver.applyHost model (Just host0) host1 cmd msgs.host

                Nothing ->
                    ( model, Cmd.none )

        Nothing ->
            ( model, Cmd.none )


hostGoneCheck : Int -> Root -> Msgs msg -> ( Root, Cmd msg )
hostGoneCheck token model msgs =
    let
        guest0 =
            case Screen.guest model.screen of
                Just g ->
                    Just g

                Nothing ->
                    case Screen.over model.screen of
                        Just (Over.Guest result) ->
                            Just (Over.hydrateGuest result)

                        _ ->
                            Nothing
    in
    case guest0 of
        Just g0 ->
            case GuestLink.checkHostGone model.env.settings model.env.seed token g0 of
                GuestLink.Stay g1 gcmd extra ->
                    let
                        ( m2, cmd ) =
                            TableDriver.applyGuest model (Just g0) g1 gcmd msgs.guest
                    in
                    ( m2, Cmd.batch [ cmd, extra ] )

                GuestLink.BackToLobby lobby ->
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


motionMsg : Transition.AnimMsg -> Root -> ( Root, Cmd msg )
motionMsg animMsg model =
    let
        env =
            model.env

        ( motion, _ ) =
            Transition.update animMsg env.motion
    in
    ( { model | env = { env | motion = motion } }, Cmd.none )


leaveOnline : Root -> Msgs msg -> ( Root, Cmd msg )
leaveOnline model msgs =
    let
        connection =
            Screen.presence model.screen
                |> Maybe.map .connection
                |> Maybe.withDefault Conn.idle

        -- leaveOp policy matches Lobby (incl. Nothing+non-idle → EmitLeave).
        leaveCmd =
            case OnlinePresence.leaveOp connection of
                OnlinePresence.EmitClosedThenLeave ->
                    Cmd.map msgs.host (HostLink.leaveCmds connection)

                OnlinePresence.EmitLeave ->
                    Ports.peerCmd OnlinePresence.encodeLeave

                OnlinePresence.NoLeave ->
                    Cmd.none

        lobby =
            Lobby.init { oname = model.env.settings.oname, seed = model.env.seed }

        nextScreen =
            if Screen.isLobby model.screen then
                Screen.quit { mode = Setup.Local, settings = model.env.settings } model.screen
                    |> Maybe.withDefault (Screen.setup { mode = Setup.Local, settings = model.env.settings })

            else
                Screen.enterLobby lobby model.screen
                    |> Maybe.withDefault (Screen.setup { mode = Setup.Local, settings = model.env.settings })
    in
    ( { model | screen = nextScreen }, leaveCmd )


applyGuestLink : Msgs msg -> Root -> GuestLink.Outcome msg -> ( Root, Cmd msg )
applyGuestLink msgs model out =
    case out of
        GuestLink.Stay guest1 gcmd extra ->
            let
                ( m2, cmd ) =
                    TableDriver.applyGuest model (Screen.currentGuest model.screen) guest1 gcmd msgs.guest
            in
            ( m2, Cmd.batch [ cmd, extra ] )

        GuestLink.BackToLobby lobby ->
            case Screen.enterLobby lobby model.screen of
                Just screen ->
                    ( { model | screen = screen }, Cmd.none )

                Nothing ->
                    ( { model
                        | screen =
                            Screen.setup Setup.init
                                |> Screen.enterLobby lobby
                                |> Maybe.withDefault (Screen.setup Setup.init)
                      }
                    , Cmd.none
                    )


isOnlineGuest : Root -> Bool
isOnlineGuest model =
    case Screen.presence model.screen of
        Just p ->
            Conn.role p.connection == Just Guest

        Nothing ->
            False


isSettingsMsg : Setup.Msg -> Bool
isSettingsMsg msg =
    case msg of
        Setup.SetSpeed _ ->
            True

        Setup.SetTk _ ->
            True

        Setup.SetAuto _ ->
            True

        Setup.SetSound _ ->
            True

        Setup.SetMode _ ->
            True

        Setup.IncPlayers ->
            True

        Setup.DecPlayers ->
            True

        Setup.NameInput _ _ ->
            True

        Setup.ToggleCpu _ ->
            True

        Setup.IncMin ->
            True

        Setup.DecMin ->
            True

        _ ->
            False


mapSettings : (Settings.Settings -> Settings.Settings) -> Root -> Root
mapSettings f model =
    let
        env =
            model.env
    in
    { model | env = { env | settings = f env.settings } }


persist : Root -> ( Root, Cmd msg )
persist model =
    ( model, Ports.settingsSave (Settings.encode model.env.settings) )
