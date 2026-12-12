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
import Page.Table.Local as LocalTable
import Ports
import Settings exposing (Speed)
import Time


type alias Msgs msg =
    { setup : Setup.Msg -> msg
    , lobby : Lobby.Msg -> msg
    , table : TableDriver.Msg -> msg
    , over : Over.Msg -> msg
    , hostGoneCheck : Int -> msg
    }


handleSetup : Msgs msg -> Setup.Msg -> Root -> ( Root, Cmd msg )
handleSetup msgs setupMsg model =
    case Screen.query model.screen of
        Screen.AtSetup setup0 ->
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
                        TableDriver.apply model1
                            Nothing
                            (Screen.Local local1)
                            (Cmd.map (msgs.table << TableDriver.Local) (LocalTable.effectsToCmd effects))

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
                    case Screen.step (Screen.EnterLobby lobby) model1.screen of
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

        _ ->
            ( model, Cmd.none )


handleLobby : Msgs msg -> Lobby.Msg -> Root -> ( Root, Cmd msg )
handleLobby msgs lobbyMsg model =
    case Screen.query model.screen of
        Screen.AtLobby lobby0 ->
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
                                    TableDriver.apply model1
                                        Nothing
                                        (Screen.Host host0)
                                        (Cmd.map (msgs.table << TableDriver.Host) hcmd)
                            in
                            ( m2, Cmd.batch [ mapped, acmd ] )

        _ ->
            ( model, Cmd.none )


handleOver : Msgs msg -> Over.Msg -> Root -> ( Root, Cmd msg )
handleOver msgs overMsg model =
    case Screen.query model.screen of
        Screen.AtOver over0 ->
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
                    ( { model1 | screen = quitToLocalSetup model1 }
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

                                lcmd =
                                    Cmd.map (msgs.table << TableDriver.Local) (LocalTable.effectsToCmd effects)
                            in
                            case Screen.step (Screen.Rematch (Screen.Local local1)) model1.screen of
                                Just screen ->
                                    TableDriver.apply { model1 | screen = screen } Nothing (Screen.Local local1) lcmd

                                Nothing ->
                                    ( model1, mapped )

                        Over.Host hostResult ->
                            let
                                host0 =
                                    Over.hydrateHost hostResult

                                ( host1, hcmd0 ) =
                                    HostLink.rematch (TableDriver.hostConfig model1) model1.env.settings model1.env.seed host0

                                hcmd =
                                    Cmd.map (msgs.table << TableDriver.Host) hcmd0
                            in
                            case Screen.step (Screen.Rematch (Screen.Host host1)) model1.screen of
                                Just screen ->
                                    TableDriver.apply { model1 | screen = screen }
                                        (Just (Screen.Host host0))
                                        (Screen.Host host1)
                                        hcmd

                                Nothing ->
                                    TableDriver.apply model1
                                        (Just (Screen.Host host0))
                                        (Screen.Host host1)
                                        hcmd

                        Over.Guest _ ->
                            ( model1, mapped )

        _ ->
            ( model, Cmd.none )


handlePeer : Msgs msg -> Decode.Value -> Root -> ( Root, Cmd msg )
handlePeer msgs value model =
    case Screen.query model.screen of
        Screen.AtLobby lobby ->
            case Decode.decodeValue (Decode.field "t" Decode.string) value of
                Ok "st" ->
                    if isOnlineGuest model then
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

                    else
                        handleLobby msgs (Lobby.PeerMsg value) model

                _ ->
                    handleLobby msgs (Lobby.PeerMsg value) model

        Screen.AtTable (Screen.Host host0) ->
            let
                ( host1, cmd ) =
                    HostLink.handlePeer (TableDriver.hostConfig model) model.env.settings value host0
            in
            TableDriver.apply model
                (Just (Screen.Host host0))
                (Screen.Host host1)
                (Cmd.map (msgs.table << TableDriver.Host) cmd)

        Screen.AtTable (Screen.Guest guest0) ->
            applyGuestLink msgs
                model
                (GuestLink.handlePeer (TableDriver.guestConfig model)
                    model.env.settings
                    model.env.seed
                    msgs.hostGoneCheck
                    value
                    guest0
                )

        Screen.AtOver (Over.Guest guestResult) ->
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
                    case Screen.query model.screen of
                        Screen.AtSetup setup0 ->
                            Screen.setup
                                { setup0
                                    | settings = settings
                                    , mode =
                                        if s.mode == "online" then
                                            Setup.Online

                                        else
                                            Setup.Local
                                }

                        _ ->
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
    TableDriver.setAuto auto model msgs.table


quitToSetup : Root -> ( Root, Cmd msg )
quitToSetup model =
    ( { model | screen = quitToLocalSetup model }
    , Cmd.none
    )


guestRequestPause : Root -> Msgs msg -> ( Root, Cmd msg )
guestRequestPause model msgs =
    case Screen.query model.screen of
        Screen.AtTable (Screen.Guest guest0) ->
            let
                chrome =
                    guest0.chrome

                guest1 =
                    { guest0 | chrome = { chrome | menuOpen = False } }

                ( m2, cmd ) =
                    TableDriver.apply model
                        (Just (Screen.Guest guest0))
                        (Screen.Guest guest1)
                        Cmd.none
            in
            ( m2, Cmd.batch [ cmd, Ports.peerCmd (OnlineGuest.encodeEmitAct Protocol.Pause) ] )

        _ ->
            ( model, Cmd.none )


hostHeartbeat : Time.Posix -> Root -> Msgs msg -> ( Root, Cmd msg )
hostHeartbeat posix model msgs =
    case Screen.query model.screen of
        Screen.AtTable (Screen.Host host0) ->
            case HostLink.heartbeat (TableDriver.hostConfig model) (toFloat (Time.posixToMillis posix)) host0 of
                Just ( host1, cmd ) ->
                    TableDriver.apply model
                        (Just (Screen.Host host0))
                        (Screen.Host host1)
                        (Cmd.map (msgs.table << TableDriver.Host) cmd)

                Nothing ->
                    ( model, Cmd.none )

        _ ->
            ( model, Cmd.none )


hostGoneCheck : Int -> Root -> Msgs msg -> ( Root, Cmd msg )
hostGoneCheck token model msgs =
    case Screen.currentGuest model.screen of
        Just g0 ->
            case GuestLink.checkHostGone model.env.settings model.env.seed token g0 of
                GuestTable.Stay g1 gcmd extra ->
                    let
                        ( m2, cmd ) =
                            TableDriver.apply model
                                (Just (Screen.Guest g0))
                                (Screen.Guest g1)
                                (Cmd.map (msgs.table << TableDriver.Guest) gcmd)
                    in
                    ( m2, Cmd.batch [ cmd, extra ] )

                GuestTable.BackToLobby lobby ->
                    ( { model | screen = enterLobbyOrReset lobby model.screen }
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
                    Cmd.map (msgs.table << TableDriver.Host) (HostLink.leaveCmds connection)

                OnlinePresence.EmitLeave ->
                    Ports.peerCmd OnlinePresence.encodeLeave

                OnlinePresence.NoLeave ->
                    Cmd.none

        lobby =
            Lobby.init { oname = model.env.settings.oname, seed = model.env.seed }

        nextScreen =
            case Screen.query model.screen of
                Screen.AtLobby _ ->
                    quitToLocalSetup model

                _ ->
                    Screen.step (Screen.EnterLobby lobby) model.screen
                        |> Maybe.withDefault (Screen.setup { mode = Setup.Local, settings = model.env.settings })
    in
    ( { model | screen = nextScreen }, leaveCmd )


applyGuestLink : Msgs msg -> Root -> GuestTable.Outcome msg -> ( Root, Cmd msg )
applyGuestLink msgs model out =
    case out of
        GuestTable.Stay guest1 gcmd extra ->
            let
                prev =
                    Screen.currentGuest model.screen
                        |> Maybe.map Screen.Guest

                ( m2, cmd ) =
                    TableDriver.apply model
                        prev
                        (Screen.Guest guest1)
                        (Cmd.map (msgs.table << TableDriver.Guest) gcmd)
            in
            ( m2, Cmd.batch [ cmd, extra ] )

        GuestTable.BackToLobby lobby ->
            ( { model | screen = enterLobbyOrReset lobby model.screen }
            , Cmd.none
            )


quitToLocalSetup : Root -> Screen.Screen
quitToLocalSetup model =
    let
        setup_ =
            { mode = Setup.Local, settings = model.env.settings }
    in
    Screen.step (Screen.QuitTo setup_) model.screen
        |> Maybe.withDefault (Screen.setup setup_)


enterLobbyOrReset : Lobby.Model -> Screen.Screen -> Screen.Screen
enterLobbyOrReset lobby screen =
    case Screen.step (Screen.EnterLobby lobby) screen of
        Just next ->
            next

        Nothing ->
            Screen.setup Setup.init
                |> Screen.step (Screen.EnterLobby lobby)
                |> Maybe.withDefault (Screen.setup Setup.init)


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
