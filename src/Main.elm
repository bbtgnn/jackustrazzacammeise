module Main exposing (Work, Msg(..), init, main, update, view)

import Anim.Engine.Transition as Transition
import Anim.Property.Opacity as Opacity
import Anim.Property.Scale as Scale
import Env exposing (Env)
import Screen
import Browser
import Browser.Dom as Dom
import Browser.Events
import Domain.Match as Match exposing (Answer(..))
import Html exposing (Html, text)
import Json.Decode as Decode
import Local.Fx as Fx
import Local.Session as Session
import Local.Settings as Settings exposing (Settings, Speed(..))
import Local.Table as Table
import Local.Ui as Ui
import Online.Connection as Conn exposing (Connection, Event(..), Role(..))
import Online.Guest as Guest
import Online.GuestTable as GuestTable
import Online.Host as Host
import Online.HostTable as HostTable
import Online.Protocol as Protocol
import Page.Lobby as Lobby
import Page.Setup as Setup
import Ports
import Process
import Task
import Time
import View.GuestTable as GuestTableView
import View.Over as Over
import View.Table as TableView



-- APP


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



-- MODEL


type alias Model =
    { env : Env
    , screen : Screen.Screen
    }


{-| Flat working state for update/view; packed into `{ env, screen }`.
Online wire session lives on Lobby.Model or Table/Over PlayBag — not here.
-}
type alias Work =
    { mode : Setup.Mode
    , settings : Settings
    , screen : Screen.Screen
    , log : List String
    , paused : Bool
    , menuOpen : Bool
    , tLeft : Float
    , scheduleId : Int
    , afkLeft : Maybe Float
    , seed : Int
    , swapSel : Maybe Int
    , winnerName : Maybe String
    , fxOverlay : Fx.Overlay
    , fxGen : Int
    , slapId : Maybe Int
    , motion : Transition.AnimState
    , reducedMotion : Bool
    , host : Host.HostState
    , guest : Guest.GuestState
    }


{-| Online session fields that travel with Lobby / Table bag.
-}
type alias Wire =
    { connection : Connection
    , onlineCode : String
    , onlineStatus : String
    , hostRetries : Int
    , remoteHostId : Maybe String
    , hostGoneArmed : Bool
    , hostGoneCheck : Int
    }


type Msg
    = SetupMsg Setup.Msg
    | LobbyMsg Lobby.Msg
    | SettingsLoaded Decode.Value
    | GotSeed Time.Posix
    | SetSpeed Speed
    | SetTk Speed
    | SetAuto Bool
    | SetSound Bool
    | HumanTap
    | Scheduled Int
    | Clock Float
    | PauseMenu
    | Resume
    | QuitToSetup
    | PickTarget Int
    | PlayDrawnCard Int
    | SwapToggle Int
    | SwapFinish
    | FocusNoOp
    | LeaveTable
    | RematchOnline
    | GuestRequestPause
    | GuestDismissMenu
    | HostHeartbeat Time.Posix
    | HostMarkSent Float
    | PeerMsg Decode.Value
    | PublishPresence Float
    | GuestHiAfterPresence
    | PeerLeaveAfterClosed
    | HostGoneCheck Int
    | MediaIgnored
    | FxClear Int
    | MotionMsg Transition.AnimMsg



-- INIT


init : Flags -> ( Model, Cmd Msg )
init flags =
    let
        env =
            Env.init flags.reducedMotion
    in
    ( { env = env
      , screen = Screen.setup Setup.init
      }
    , Cmd.batch
        [ Ports.settingsLoad ()
        , Task.perform GotSeed Time.now
        ]
    )


idleWire : Wire
idleWire =
    { connection = Conn.idle
    , onlineCode = ""
    , onlineStatus = ""
    , hostRetries = 0
    , remoteHostId = Nothing
    , hostGoneArmed = False
    , hostGoneCheck = 0
    }


wireFromBag : Screen.PlayBag -> Wire
wireFromBag bag =
    { connection = bag.connection
    , onlineCode = bag.onlineCode
    , onlineStatus = bag.onlineStatus
    , hostRetries = bag.hostRetries
    , remoteHostId = bag.remoteHostId
    , hostGoneArmed = bag.hostGoneArmed
    , hostGoneCheck = bag.hostGoneCheck
    }


wireFromLobby : Lobby.Model -> Wire
wireFromLobby l =
    { connection = l.connection
    , onlineCode = l.onlineCode
    , onlineStatus = l.onlineStatus
    , hostRetries = l.hostRetries
    , remoteHostId = l.remoteHostId
    , hostGoneArmed = l.hostGoneArmed
    , hostGoneCheck = l.hostGoneCheck
    }


wire : Work -> Wire
wire w =
    case Screen.lobby w.screen of
        Just l ->
            wireFromLobby l

        Nothing ->
            case Screen.table w.screen of
                Just t ->
                    wireFromBag t.bag

                Nothing ->
                    case Screen.over w.screen of
                        Just o ->
                            wireFromBag o.bag

                        Nothing ->
                            idleWire


putWireOnBag : Wire -> Screen.PlayBag -> Screen.PlayBag
putWireOnBag w bag =
    { bag
        | connection = w.connection
        , onlineCode = w.onlineCode
        , onlineStatus = w.onlineStatus
        , hostRetries = w.hostRetries
        , remoteHostId = w.remoteHostId
        , hostGoneArmed = w.hostGoneArmed
        , hostGoneCheck = w.hostGoneCheck
    }


mapWire : (Wire -> Wire) -> Work -> Work
mapWire f model =
    let
        w1 =
            f (wire model)
    in
    case Screen.lobby model.screen of
        Just l ->
            { model
                | screen =
                    Screen.mapLobby
                        (\_ ->
                            { l
                                | connection = w1.connection
                                , onlineCode = w1.onlineCode
                                , onlineStatus = w1.onlineStatus
                                , hostRetries = w1.hostRetries
                                , remoteHostId = w1.remoteHostId
                                , hostGoneArmed = w1.hostGoneArmed
                                , hostGoneCheck = w1.hostGoneCheck
                                , host = model.host
                                , guest = model.guest
                            }
                        )
                        model.screen
            }

        Nothing ->
            if Screen.isTable model.screen then
                { model
                    | screen =
                        Screen.mapTable
                            (\t ->
                                let
                                    bag =
                                        t.bag
                                in
                                { t
                                    | bag =
                                        putWireOnBag w1
                                            { bag
                                                | host = model.host
                                                , guest = model.guest
                                            }
                                }
                            )
                            model.screen
                }

            else if Screen.isOver model.screen then
                { model
                    | screen =
                        Screen.mapOver
                            (\o ->
                                let
                                    bag =
                                        o.bag
                                in
                                { o
                                    | bag =
                                        putWireOnBag w1
                                            { bag
                                                | host = model.host
                                                , guest = model.guest
                                            }
                                }
                            )
                            model.screen
                }

            else
                model


unzip : Model -> Work
unzip model =
    let
        empty =
            Screen.emptyPlayBag

        bag =
            case Screen.table model.screen of
                Just t ->
                    t.bag

                Nothing ->
                    case Screen.over model.screen of
                        Just o ->
                            o.bag

                        Nothing ->
                            empty

        fromScreen =
            case Screen.lobby model.screen of
                Just l ->
                    let
                        s =
                            model.env.settings
                    in
                    { mode = Setup.Online
                    , host = l.host
                    , guest = l.guest
                    , settings = { s | oname = l.oname, mode = "online" }
                    , seed = l.seed
                    }

                Nothing ->
                    case Screen.setupModel model.screen of
                        Just s ->
                            { mode = s.mode
                            , host = Host.init
                            , guest = Guest.init
                            , settings = s.settings
                            , seed = model.env.seed
                            }

                        Nothing ->
                            { mode = bag.mode
                            , host = bag.host
                            , guest = bag.guest
                            , settings = model.env.settings
                            , seed = model.env.seed
                            }
    in
    { mode = fromScreen.mode
    , settings = fromScreen.settings
    , screen = model.screen
    , log = bag.log
    , paused = bag.paused
    , menuOpen = bag.menuOpen
    , tLeft = bag.tLeft
    , scheduleId = bag.scheduleId
    , afkLeft = bag.afkLeft
    , seed = fromScreen.seed
    , swapSel = bag.swapSel
    , winnerName = bag.winnerName
    , fxOverlay = bag.fxOverlay
    , fxGen = bag.fxGen
    , slapId = bag.slapId
    , motion = model.env.motion
    , reducedMotion = model.env.reducedMotion
    , host = fromScreen.host
    , guest = fromScreen.guest
    }


workBag : Work -> Screen.PlayBag
workBag w =
    let
        w0 =
            wire w
    in
    { mode = w.mode
    , log = w.log
    , paused = w.paused
    , menuOpen = w.menuOpen
    , tLeft = w.tLeft
    , scheduleId = w.scheduleId
    , afkLeft = w.afkLeft
    , swapSel = w.swapSel
    , winnerName = w.winnerName
    , fxOverlay = w.fxOverlay
    , fxGen = w.fxGen
    , slapId = w.slapId
    , connection = w0.connection
    , onlineCode = w0.onlineCode
    , onlineStatus = w0.onlineStatus
    , hostRetries = w0.hostRetries
    , host = w.host
    , guest = w.guest
    , remoteHostId = w0.remoteHostId
    , hostGoneArmed = w0.hostGoneArmed
    , hostGoneCheck = w0.hostGoneCheck
    }


setupFromWork : Work -> Setup.Model
setupFromWork w =
    { mode =
        if w.mode == Setup.Online then
            Setup.Local

        else
            w.mode
    , settings = w.settings
    }


zip : Work -> Model
zip w =
    let
        bag =
            workBag w

        screen =
            if Screen.isSetup w.screen then
                Screen.setup (setupFromWork w)

            else if Screen.isLobby w.screen then
                Screen.mapLobby
                    (\l ->
                        { l
                            | seed = w.seed
                            , oname = w.settings.oname
                            , host = w.host
                            , guest = w.guest
                        }
                    )
                    w.screen

            else if Screen.isTable w.screen then
                Screen.mapTable (\t -> { t | bag = bag }) w.screen

            else if Screen.isOver w.screen then
                Screen.mapOver (\o -> { o | bag = bag }) w.screen

            else
                w.screen
    in
    { env =
        { settings = w.settings
        , seed = w.seed
        , reducedMotion = w.reducedMotion
        , motion = w.motion
        }
    , screen = screen
    }


withWork : (Work -> ( Work, Cmd Msg )) -> Model -> ( Model, Cmd Msg )
withWork f model =
    let
        ( w2, cmd ) =
            f (unzip model)
    in
    ( zip w2, cmd )



-- UPDATE


update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    withWork (updateWork msg) model


updateWork : Msg -> Work -> ( Work, Cmd Msg )
updateWork msg model =
    case msg of
        SetupMsg setupMsg ->
            handleSetupMsg setupMsg model

        LobbyMsg lobbyMsg ->
            handleLobbyMsg lobbyMsg model

        SettingsLoaded value ->
            case Decode.decodeValue Settings.decoder value of
                Ok s ->
                    ( { model
                        | settings = Settings.clampRoster (List.length s.players) s
                        , mode =
                            if s.mode == "online" then
                                Setup.Online

                            else
                                Setup.Local
                      }
                    , Cmd.none
                    )

                Err _ ->
                    ( model, Cmd.none )

        GotSeed posix ->
            ( { model | seed = Time.posixToMillis posix }, Cmd.none )

        SetSpeed speed ->
            persist { model | settings = let s = model.settings in { s | speed = speed } }

        SetTk tk ->
            persist { model | settings = let s = model.settings in { s | tk = tk } }

        SetAuto auto ->
            let
                s =
                    model.settings

                next0 =
                    { model | settings = { s | auto = auto } }

                next =
                    if isOnlineHost next0 then
                        setHostSeatAuto auto next0

                    else
                        next0

                save =
                    Ports.settingsSave (Settings.encode next.settings)

                guestAct =
                    if isOnlineGuest model && Screen.isTable model.screen then
                        guestEmit (Protocol.Auto auto)

                    else
                        Cmd.none
            in
            if Screen.isLocalPlay model.screen && auto then
                case Screen.match model.screen of
                    Just m ->
                        let
                            ( m2, cmd ) =
                                applyLocal next
                                    (Table.update Table.AutoKick (localConfig next) m (localState next))
                        in
                        ( m2, Cmd.batch [ save, guestAct, cmd ] )

                    Nothing ->
                        ( next, Cmd.batch [ save, guestAct ] )

            else if Screen.isHostPlay next.screen then
                -- Mirror peer DoAuto: binding/`au` changes Broadcast even when AutoKick is a no-op.
                if auto then
                    case Screen.match next.screen of
                        Just m ->
                            case HostTable.update HostTable.AutoKick (hostConfig next) m (hostState next) of
                                ( _, _, [] ) ->
                                    let
                                        ( m2, bcmd ) =
                                            broadcastHost next
                                    in
                                    ( m2, Cmd.batch [ save, guestAct, bcmd ] )

                                triple ->
                                    let
                                        ( m2, cmd ) =
                                            applyHost next triple
                                    in
                                    ( m2, Cmd.batch [ save, guestAct, cmd ] )

                        Nothing ->
                            ( next, Cmd.batch [ save, guestAct ] )

                else
                    let
                        ( m2, bcmd ) =
                            broadcastHost next
                    in
                    ( m2, Cmd.batch [ save, guestAct, bcmd ] )

            else
                ( next, Cmd.batch [ save, guestAct ] )

        SetSound sound ->
            persist { model | settings = let s = model.settings in { s | sound = sound } }


        HumanTap ->
            if isOnlineGuest model then
                applyGuest model
                    (GuestTable.update GuestTable.HumanTap (guestConfig model) model.guest (guestState model))

            else if Screen.isLocalPlay model.screen then
                case Screen.match model.screen of
                    Just m ->
                        applyLocal model
                            (Table.update Table.HumanTap (localConfig model) m (localState model))

                    Nothing ->
                        ( model, Cmd.none )

            else if Screen.isHostPlay model.screen then
                case Screen.match model.screen of
                    Just m ->
                        applyHost model
                            (HostTable.update HostTable.HumanTap (hostConfig model) m (hostState model))

                    Nothing ->
                        ( model, Cmd.none )

            else
                ( model, Cmd.none )

        Scheduled sid ->
            if sid /= model.scheduleId then
                ( model, Cmd.none )

            else if Screen.isLocalPlay model.screen then
                case Screen.match model.screen of
                    Just m ->
                        applyLocal model
                            (Table.update (Table.Scheduled sid) (localConfig model) m (localState model))

                    Nothing ->
                        ( model, Cmd.none )

            else if Screen.isHostPlay model.screen then
                case Screen.match model.screen of
                    Just m ->
                        applyHost model
                            (HostTable.update (HostTable.Scheduled sid) (hostConfig model) m (hostState model))

                    Nothing ->
                        ( model, Cmd.none )

            else
                ( model, Cmd.none )

        Clock dt ->
            if isOnlineGuest model then
                applyGuest model
                    (GuestTable.update (GuestTable.Clock dt) (guestConfig model) model.guest (guestState model))

            else if Screen.isLocalPlay model.screen then
                case Screen.match model.screen of
                    Just m ->
                        applyLocal model
                            (Table.update (Table.Clock dt) (localConfig model) m (localState model))

                    Nothing ->
                        ( model, Cmd.none )

            else if Screen.isHostPlay model.screen then
                case Screen.match model.screen of
                    Just m ->
                        applyHost model
                            (HostTable.update (HostTable.Clock dt) (hostConfig model) m (hostState model))

                    Nothing ->
                        ( model, Cmd.none )

            else
                ( model, Cmd.none )

        PauseMenu ->
            if isOnlineGuest model then
                if not (Screen.isTable model.screen) || model.guest.snap == Nothing then
                    ( model, Cmd.none )

                else
                    ( { model | menuOpen = True, motion = animateModal model.motion }
                    , focusId (Ui.dialogSpec "pause-title").focusId
                    )

            else if not (Screen.isTable model.screen) || Screen.match model.screen == Nothing then
                ( model, Cmd.none )

            else if model.paused then
                ( { model | menuOpen = True }
                , focusId (Ui.dialogSpec "pause-title").focusId
                )

            else if Screen.isHostPlay model.screen then
                case Screen.match model.screen of
                    Just m ->
                        let
                            pauseSeat =
                                Conn.peers (wire model).connection
                                    |> List.filter .sameTab
                                    |> List.head
                                    |> Maybe.andThen
                                        (\p ->
                                            Host.seatForPeer p.peer model.host.bindings m
                                        )
                                    |> Maybe.withDefault 0

                            ( m2, cmd ) =
                                applyHost model
                                    (HostTable.update (HostTable.Pause { pauseSeat = pauseSeat })
                                        (hostConfig model)
                                        m
                                        (hostState model)
                                    )
                        in
                        ( { m2 | menuOpen = True, motion = animateModal m2.motion }
                        , Cmd.batch [ focusId (Ui.dialogSpec "pause-title").focusId, cmd ]
                        )

                    Nothing ->
                        ( model, Cmd.none )

            else
                let
                    next =
                        { model
                            | paused = True
                            , menuOpen = True
                            , afkLeft = Just (toFloat Match.afkMs)
                            , log = pushLog "Pausa (max 10 secondi)." model.log
                            , motion = animateModal model.motion
                        }
                in
                ( next, focusId (Ui.dialogSpec "pause-title").focusId )

        Resume ->
            if isOnlineGuest model then
                ( { model | menuOpen = False }, guestEmit Protocol.Resume )

            else if Screen.isLocalPlay model.screen then
                case Screen.match model.screen of
                    Just m ->
                        applyLocal { model | menuOpen = False }
                            (Table.update (Table.Resume False) (localConfig { model | menuOpen = False }) m (localState model))
                            |> withFocus Ui.pauseFocusRestore

                    Nothing ->
                        ( { model | menuOpen = False }, Cmd.none )

            else if Screen.isHostPlay model.screen then
                case Screen.match model.screen of
                    Just m ->
                        applyHost { model | menuOpen = False }
                            (HostTable.update (HostTable.Resume False)
                                (hostConfig { model | menuOpen = False })
                                m
                                (hostState model)
                            )
                            |> withFocus Ui.pauseFocusRestore

                    Nothing ->
                        ( { model | menuOpen = False }, Cmd.none )

            else
                ( { model | menuOpen = False }, Cmd.none )

        QuitToSetup ->
            if model.mode == Setup.Online then
                leaveOnline model

            else
                ( { model
                    | screen = Screen.setup (setupFromWork model)
                    , paused = False
                    , menuOpen = False
                    , log = []
                    , afkLeft = Nothing
                    , swapSel = Nothing
                    , winnerName = Nothing
                    , scheduleId = model.scheduleId + 1
                    , fxOverlay = Fx.emptyOverlay
                    , slapId = Nothing
                  }
                , Cmd.none
                )

        PickTarget idx ->
            if isOnlineGuest model then
                ( model, guestEmit (Protocol.Pick idx) )

            else if Screen.isLocalPlay model.screen then
                localAnswer (PickFromTarget idx) model

            else
                hostAnswer (PickFromTarget idx) model

        PlayDrawnCard idx ->
            if isOnlineGuest model then
                ( model, guestEmit (Protocol.Reg idx) )

            else if Screen.isLocalPlay model.screen then
                localAnswer (PlayDrawn idx) model

            else
                hostAnswer (PlayDrawn idx) model

        SwapToggle j ->
            if isOnlineGuest model then
                case model.swapSel of
                    Nothing ->
                        ( { model | swapSel = Just j }, Cmd.none )

                    Just a ->
                        if a == j then
                            ( { model | swapSel = Nothing }, Cmd.none )

                        else
                            ( { model | swapSel = Nothing }, guestEmit (Protocol.Swap a j) )

            else
                case model.swapSel of
                    Nothing ->
                        ( { model | swapSel = Just j }, Cmd.none )

                    Just a ->
                        if a == j then
                            ( { model | swapSel = Nothing }, Cmd.none )

                        else if Screen.isLocalPlay model.screen then
                            localAnswer (SwapSeats a j) { model | swapSel = Nothing }

                        else
                            hostAnswer (SwapSeats a j) { model | swapSel = Nothing }

        SwapFinish ->
            if isOnlineGuest model then
                ( { model | swapSel = Nothing }, guestEmit Protocol.Done )

            else if Screen.isLocalPlay model.screen then
                localAnswer Done { model | swapSel = Nothing }

            else
                hostAnswer Done { model | swapSel = Nothing }

        FocusNoOp ->
            ( model, Cmd.none )





        LeaveTable ->
            leaveOnline model




        RematchOnline ->
            rematchOnline model

        GuestRequestPause ->
            if isOnlineGuest model then
                ( { model | menuOpen = False }, guestEmit Protocol.Pause )

            else
                ( model, Cmd.none )

        GuestDismissMenu ->
            ( { model | menuOpen = False }, Cmd.none )

        HostHeartbeat posix ->
            hostHeartbeat (Time.posixToMillis posix |> toFloat) model

        HostMarkSent t ->
            ( markHostSent t model, Cmd.none )

        PeerMsg value ->
            if Screen.isLobby model.screen then
                case Decode.decodeValue (Decode.field "t" Decode.string) value of
                    Ok "st" ->
                        if isOnlineGuest model then
                            handleGuestSt value model

                        else
                            handleLobbyMsg (Lobby.PeerMsg value) model

                    _ ->
                        handleLobbyMsg (Lobby.PeerMsg value) model

            else
                handlePeerMsg value model

        PublishPresence t ->
            if Screen.isLobby model.screen then
                handleLobbyMsg (Lobby.PublishPresence t) model

            else
                case Conn.role (wire model).connection of
                    Just r ->
                        let
                            hiAfter =
                                case r of
                                    Guest ->
                                        Task.succeed () |> Task.perform (\_ -> GuestHiAfterPresence)

                                    _ ->
                                        Cmd.none
                        in
                        ( model
                        , Cmd.batch
                            [ Ports.peerCmd (Conn.encodePresence (onlineDisplayName model) r t)
                            , hiAfter
                            ]
                        )

                    Nothing ->
                        ( model, Cmd.none )

        GuestHiAfterPresence ->
            if isOnlineGuest model then
                ( model, Ports.peerCmd (Guest.encodeEmitAct Protocol.Hi) )

            else
                ( model, Cmd.none )

        PeerLeaveAfterClosed ->
            if Screen.isLobby model.screen then
                handleLobbyMsg Lobby.PeerLeaveAfterClosed model

            else
                ( model, Ports.peerCmd Conn.encodeLeave )

        HostGoneCheck token ->
            if Screen.isLobby model.screen then
                handleLobbyMsg (Lobby.HostGoneCheck token) model

            else if token /= (wire model).hostGoneCheck || not (wire model).hostGoneArmed then
                ( model, Cmd.none )

            else if Conn.hostPresent (Conn.peers (wire model).connection) then
                ( mapWire (\w -> { w | hostGoneArmed = False }) model, Cmd.none )

            else
                guestTableClosed "Il banco ha lasciato la partita."
                    (mapWire
                        (\w ->
                            { w
                                | hostGoneArmed = False
                                , remoteHostId = Nothing
                            }
                        )
                        model
                    )

        MediaIgnored ->
            ( model, Cmd.none )

        FxClear gen ->
            if Screen.isLocalPlay model.screen then
                case Screen.match model.screen of
                    Just m ->
                        applyLocal model
                            (Table.update (Table.ClearFx gen) (localConfig model) m (localState model))

                    Nothing ->
                        if gen /= model.fxGen then
                            ( model, Cmd.none )

                        else
                            ( { model | fxOverlay = Fx.emptyOverlay }, Cmd.none )

            else if Screen.isHostPlay model.screen then
                case Screen.match model.screen of
                    Just m ->
                        applyHost model
                            (HostTable.update (HostTable.ClearFx gen) (hostConfig model) m (hostState model))

                    Nothing ->
                        ( model, Cmd.none )

            else if isOnlineGuest model then
                applyGuest model
                    (GuestTable.update (GuestTable.ClearFx gen) (guestConfig model) model.guest (guestState model))

            else if gen /= model.fxGen then
                ( model, Cmd.none )

            else
                ( { model | fxOverlay = Fx.emptyOverlay }, Cmd.none )

        MotionMsg animMsg ->
            let
                ( motion, _ ) =
                    Transition.update animMsg model.motion
            in
            ( { model | motion = motion }, Cmd.none )



handleSetupMsg : Setup.Msg -> Work -> ( Work, Cmd Msg )
handleSetupMsg setupMsg model =
    let
        setup0 =
            setupFromWork model

        ( setup1, intent ) =
            Setup.update setupMsg setup0

        model1 =
            { model
                | mode = setup1.mode
                , settings = setup1.settings
                , screen = Screen.setup setup1
            }
    in
    case intent of
        Setup.NoIntent ->
            case setupMsg of
                Setup.SetSpeed _ ->
                    persist model1

                Setup.SetTk _ ->
                    persist model1

                Setup.SetAuto _ ->
                    persist model1

                Setup.SetSound _ ->
                    persist model1

                Setup.SetMode _ ->
                    persist model1

                Setup.IncPlayers ->
                    persist model1

                Setup.DecPlayers ->
                    persist model1

                Setup.NameInput _ _ ->
                    persist model1

                Setup.ToggleCpu _ ->
                    persist model1

                Setup.IncMin ->
                    persist model1

                Setup.DecMin ->
                    persist model1

                _ ->
                    ( model1, Cmd.none )

        Setup.RequestStartLocal ->
            if model1.mode /= Setup.Local then
                ( model1, Cmd.none )

            else
                beginMatch model1

        Setup.RequestEnterLobby ->
            enterLobbyScreen model1


handleLobbyMsg : Lobby.Msg -> Work -> ( Work, Cmd Msg )
handleLobbyMsg lobbyMsg model =
    case Screen.lobby model.screen of
        Nothing ->
            ( model, Cmd.none )

        Just lobby0 ->
            let
                ( lobby1, cmd, intent ) =
                    Lobby.update lobbyMsg lobby0

                model1 =
                    { model
                        | screen = Screen.mapLobby (\_ -> lobby1) model.screen
                        , host = lobby1.host
                        , guest = lobby1.guest
                        , seed = lobby1.seed
                        , mode = Setup.Online
                        , settings =
                            let
                                s =
                                    model.settings
                            in
                            { s | oname = lobby1.oname, mode = "online" }
                    }

                mapped =
                    Cmd.map LobbyMsg cmd
            in
            case intent of
                Lobby.Stay ->
                    case lobbyMsg of
                        Lobby.NameInput _ ->
                            ( model1, Cmd.batch [ mapped, Ports.settingsSave (Settings.encode model1.settings) ] )

                        Lobby.CreateTable ->
                            ( model1, Cmd.batch [ mapped, Ports.settingsSave (Settings.encode model1.settings) ] )

                        Lobby.JoinTable ->
                            ( model1, Cmd.batch [ mapped, Ports.settingsSave (Settings.encode model1.settings) ] )

                        _ ->
                            ( model1, mapped )

                Lobby.QuitToSetup ->
                    ( { model1
                        | screen = Screen.setup (setupFromWork { model1 | mode = Setup.Local })
                        , mode = Setup.Local
                        , host = Host.init
                        , guest = Guest.init
                        , paused = False
                        , menuOpen = False
                        , scheduleId = model1.scheduleId + 1
                      }
                    , mapped
                    )

                Lobby.StartOnlineMatch ->
                    beginOnlineMatch model1


enterLobbyScreen : Work -> ( Work, Cmd Msg )
enterLobbyScreen model =
    let
        lobby =
            Lobby.init { oname = model.settings.oname, seed = model.seed }

        settings1 =
            let
                s =
                    model.settings
            in
            { s | mode = "online" }
    in
    case Screen.enterLobby lobby model.screen of
        Just screen ->
            ( { model
                | screen = screen
                , mode = Setup.Online
                , host = lobby.host
                , guest = lobby.guest
                , settings = settings1
              }
            , Ports.settingsSave (Settings.encode settings1)
            )

        Nothing ->
            ( model, Cmd.none )



-- MATCH FLOW


beginMatch : Work -> ( Work, Cmd Msg )
beginMatch model =
    let
        ( m0, st, effects ) =
            Table.begin (localConfig model)
    in
    applyLocalEnter { model | menuOpen = False } ( m0, st, effects )


localConfig : Work -> Table.Config
localConfig model =
    { settings = model.settings
    , menuOpen = model.menuOpen
    , seed = model.seed
    , scheduleId = model.scheduleId
    , fxGen = model.fxGen
    , autoForSeat = \i -> seatIsAuto model i
    }


localState : Work -> Table.State
localState model =
    { paused = model.paused
    , tLeft = model.tLeft
    , scheduleId = model.scheduleId
    , afkLeft = model.afkLeft
    , winnerName = model.winnerName
    , fxOverlay = model.fxOverlay
    , fxGen = model.fxGen
    , slapId = model.slapId
    , log = model.log
    , swapSel = model.swapSel
    , seed = model.seed
    }


localAnswer : Answer -> Work -> ( Work, Cmd Msg )
localAnswer ans model =
    case Screen.match model.screen of
        Just m ->
            applyLocal model
                (Table.update (Table.Answer ans) (localConfig model) m (localState model))

        Nothing ->
            ( model, Cmd.none )


applyLocalEnter : Work -> ( Match.Match, Table.State, List Table.Effect ) -> ( Work, Cmd Msg )
applyLocalEnter model ( m, st, effects ) =
    applyLocalWith
        (\scr -> Screen.enterLocal m (workBag model) scr |> Maybe.withDefault scr)
        model
        ( m, st, effects )


applyLocal : Work -> ( Match.Match, Table.State, List Table.Effect ) -> ( Work, Cmd Msg )
applyLocal model ( m, st, effects ) =
    applyLocalWith
        (\app -> Screen.syncMatch m app |> Maybe.withDefault (Screen.putMatch m app))
        model
        ( m, st, effects )


applyLocalWith :
    (Screen.Screen -> Screen.Screen)
    -> Work
    -> ( Match.Match, Table.State, List Table.Effect )
    -> ( Work, Cmd Msg )
applyLocalWith putApp model ( m, st, effects ) =
    let
        prevPrompt =
            Screen.match model.screen
                |> Maybe.andThen Match.prompt

        promptAppeared =
            prevPrompt == Nothing && Match.prompt m /= Nothing

        over =
            Match.isOver m

        overlay =
            st.fxOverlay

        motion =
            model.motion
                |> (\ms ->
                        if overlay.toast /= Nothing && overlay.toast /= model.fxOverlay.toast then
                            animateToast ms

                        else
                            ms
                   )
                |> (\ms ->
                        if overlay.shout /= Nothing && overlay.shout /= model.fxOverlay.shout then
                            animateShout ms

                        else
                            ms
                   )
                |> (\ms ->
                        if promptAppeared || (over && not (Screen.isOver model.screen)) then
                            animateModal ms

                        else
                            ms
                   )

        next =
            { model
                | screen = putApp model.screen
                , paused = st.paused
                , tLeft = st.tLeft
                , scheduleId = st.scheduleId
                , afkLeft = st.afkLeft
                , winnerName = st.winnerName
                , fxOverlay = st.fxOverlay
                , fxGen = st.fxGen
                , slapId = st.slapId
                , log = st.log
                , swapSel = st.swapSel
                , seed = st.seed
                , motion = motion
            }
    in
    ( next, mapLocalEffects effects )


mapLocalEffects : List Table.Effect -> Cmd Msg
mapLocalEffects effects =
    effects
        |> List.map
            (\e ->
                case e of
                    Table.Schedule sid ms ->
                        schedule sid ms

                    Table.Media vals ->
                        vals
                            |> List.map Ports.mediaCmd
                            |> Cmd.batch

                    Table.Focus id ->
                        focusId id

                    Table.SleepClearFx gen ms ->
                        Process.sleep (toFloat ms)
                            |> Task.perform (\_ -> FxClear gen)
            )
        |> Cmd.batch


hostConfig : Work -> HostTable.Config
hostConfig model =
    { settings = model.settings
    , menuOpen = model.menuOpen
    , bindings = model.host.bindings
    , autoForSeat = \i -> seatIsAuto model i
    }


hostState : Work -> HostTable.State
hostState model =
    { paused = model.paused
    , tLeft = model.tLeft
    , scheduleId = model.scheduleId
    , afkLeft = model.afkLeft
    , winnerName = model.winnerName
    , fxOverlay = model.fxOverlay
    , fxGen = model.fxGen
    , slapId = model.slapId
    , log = model.log
    , swapSel = model.swapSel
    , seed = model.seed
    , waitSeq = model.host.waitSeq
    , fxq = model.host.fxq
    , pauseSeat = model.host.pauseSeat
    , episode = model.host.episode
    , seq = model.host.seq
    }


hostAnswer : Answer -> Work -> ( Work, Cmd Msg )
hostAnswer ans model =
    case Screen.match model.screen of
        Just m ->
            applyHost model
                (HostTable.update (HostTable.Answer ans) (hostConfig model) m (hostState model))

        Nothing ->
            ( model, Cmd.none )


applyHostEnter : Work -> ( Match.Match, HostTable.State, List HostTable.Effect ) -> ( Work, Cmd Msg )
applyHostEnter model result =
    applyHostWith
        (\scr m -> Screen.enterHost m (workBag model) scr |> Maybe.withDefault scr)
        model
        result


applyHostRematch : Work -> ( Match.Match, HostTable.State, List HostTable.Effect ) -> ( Work, Cmd Msg )
applyHostRematch model result =
    applyHostWith
        (\scr m -> Screen.rematchHost m (workBag model) scr |> Maybe.withDefault scr)
        model
        result


applyHost : Work -> ( Match.Match, HostTable.State, List HostTable.Effect ) -> ( Work, Cmd Msg )
applyHost model result =
    applyHostWith
        (\app m -> Screen.syncMatch m app |> Maybe.withDefault (Screen.putMatch m app))
        model
        result


applyHostWith :
    (Screen.Screen -> Match.Match -> Screen.Screen)
    -> Work
    -> ( Match.Match, HostTable.State, List HostTable.Effect )
    -> ( Work, Cmd Msg )
applyHostWith putApp model ( m, st, effects ) =
    let
        prevPrompt =
            Screen.match model.screen
                |> Maybe.andThen Match.prompt

        promptAppeared =
            prevPrompt == Nothing && Match.prompt m /= Nothing

        over =
            Match.isOver m

        overlay =
            st.fxOverlay

        motion =
            model.motion
                |> (\ms ->
                        if overlay.toast /= Nothing && overlay.toast /= model.fxOverlay.toast then
                            animateToast ms

                        else
                            ms
                   )
                |> (\ms ->
                        if overlay.shout /= Nothing && overlay.shout /= model.fxOverlay.shout then
                            animateShout ms

                        else
                            ms
                   )
                |> (\ms ->
                        if promptAppeared || (over && not (Screen.isOver model.screen)) then
                            animateModal ms

                        else
                            ms
                   )

        h =
            model.host

        next =
            { model
                | screen = putApp model.screen m
                , paused = st.paused
                , tLeft = st.tLeft
                , scheduleId = st.scheduleId
                , afkLeft = st.afkLeft
                , winnerName = st.winnerName
                , fxOverlay = st.fxOverlay
                , fxGen = st.fxGen
                , slapId = st.slapId
                , log = st.log
                , swapSel = st.swapSel
                , seed = st.seed
                , motion = motion
                , host =
                    { h
                        | waitSeq = st.waitSeq
                        , fxq = st.fxq
                        , pauseSeat = st.pauseSeat
                        , episode = st.episode
                        , seq = st.seq
                    }
            }
    in
    mapHostEffects next effects


mapHostEffects : Work -> List HostTable.Effect -> ( Work, Cmd Msg )
mapHostEffects model effects =
    let
        foldEffect e ( mAcc, cmds ) =
            case e of
                HostTable.Schedule sid ms ->
                    ( mAcc, schedule sid ms :: cmds )

                HostTable.Media vals ->
                    ( mAcc, Cmd.batch (List.map Ports.mediaCmd vals) :: cmds )

                HostTable.Focus id ->
                    ( mAcc, focusId id :: cmds )

                HostTable.SleepClearFx gen ms ->
                    ( mAcc
                    , (Process.sleep (toFloat ms) |> Task.perform (\_ -> FxClear gen)) :: cmds
                    )

                HostTable.Broadcast ->
                    let
                        ( m2, bcmd ) =
                            broadcastHost mAcc
                    in
                    ( m2, bcmd :: cmds )

        ( finalModel, cmdList ) =
            List.foldl foldEffect ( model, [] ) effects
    in
    ( finalModel, Cmd.batch (List.reverse cmdList) )


guestConfig : Work -> GuestTable.Config
guestConfig model =
    { settings = model.settings
    , menuOpen = model.menuOpen
    , me = Conn.me (wire model).connection
    }


guestState : Work -> GuestTable.State
guestState model =
    { fxOverlay = model.fxOverlay
    , fxGen = model.fxGen
    , slapId = model.slapId
    , winnerName = model.winnerName
    , paused = model.paused
    , swapSel = model.swapSel
    , log = model.log
    , tLeft = model.tLeft
    }


applyGuest : Work -> ( Guest.GuestState, GuestTable.State, List GuestTable.Effect ) -> ( Work, Cmd Msg )
applyGuest model ( g, st, effects ) =
    let
        prevSnap =
            model.guest.snap

        promptAppeared =
            case ( prevSnap, g.snap ) of
                ( Just old, Just new ) ->
                    old.pr == Nothing && new.pr /= Nothing

                ( Nothing, Just new ) ->
                    new.pr /= Nothing

                _ ->
                    False

        over =
            case g.snap of
                Just snap ->
                    snap.ov || snap.go /= Nothing

                Nothing ->
                    False

        overlay =
            st.fxOverlay

        motion =
            model.motion
                |> (\ms ->
                        if overlay.toast /= Nothing && overlay.toast /= model.fxOverlay.toast then
                            animateToast ms

                        else
                            ms
                   )
                |> (\ms ->
                        if overlay.shout /= Nothing && overlay.shout /= model.fxOverlay.shout then
                            animateShout ms

                        else
                            ms
                   )
                |> (\ms ->
                        if promptAppeared || over then
                            animateModal ms

                        else
                            ms
                   )

        next =
            { model
                | guest = g
                , paused = st.paused
                , tLeft = st.tLeft
                , winnerName = st.winnerName
                , fxOverlay = st.fxOverlay
                , fxGen = st.fxGen
                , slapId = st.slapId
                , log = st.log
                , swapSel = st.swapSel
                , motion = motion
                , menuOpen =
                    if st.paused then
                        False

                    else
                        model.menuOpen
            }
    in
    ( next, mapGuestEffects effects )


mapGuestEffects : List GuestTable.Effect -> Cmd Msg
mapGuestEffects effects =
    effects
        |> List.map
            (\e ->
                case e of
                    GuestTable.Media vals ->
                        vals
                            |> List.map Ports.mediaCmd
                            |> Cmd.batch

                    GuestTable.SleepClearFx gen ms ->
                        Process.sleep (toFloat ms)
                            |> Task.perform (\_ -> FxClear gen)

                    GuestTable.EmitAct act ->
                        guestEmit act

                    GuestTable.Focus id ->
                        focusId id
            )
        |> Cmd.batch


schedule : Int -> Int -> Cmd Msg
schedule sid ms =
    Process.sleep (toFloat ms)
        |> Task.perform (\_ -> Scheduled sid)



-- ONLINE TABLE (2a lobby + 2b Host authority)


isOnlineHost : Work -> Bool
isOnlineHost model =
    model.mode == Setup.Online && Conn.role (wire model).connection == Just Host


isOnlineGuest : Work -> Bool
isOnlineGuest model =
    model.mode == Setup.Online && Conn.role (wire model).connection == Just Guest


guestEmit : Protocol.Action -> Cmd Msg
guestEmit act =
    Ports.peerCmd (Guest.encodeEmitAct act)


seatIsAuto : Work -> Int -> Bool
seatIsAuto model i =
    if isOnlineHost model then
        model.host.bindings
            |> List.drop i
            |> List.head
            |> Maybe.map .auto
            |> Maybe.withDefault False

    else
        model.settings.auto


setHostSeatAuto : Bool -> Work -> Work
setHostSeatAuto on model =
    let
        h =
            model.host

        me =
            Conn.peers (wire model).connection
                |> List.filter .sameTab
                |> List.head
                |> Maybe.map .peer
    in
    { model
        | host =
            { h
                | bindings =
                    List.map
                        (\b ->
                            case me of
                                Just pid ->
                                    if b.peer == Just pid then
                                        { b | auto = on }

                                    else
                                        b

                                Nothing ->
                                    b
                        )
                        h.bindings
            }
    }


codeAlphabet : String
codeAlphabet =
    "abcdefghjkmnpqrstuvwxyz23456789"


randomCode : Int -> ( String, Int )
randomCode seed0 =
    let
        step : Int -> ( String, Int ) -> ( String, Int )
        step _ ( acc, seed ) =
            let
                n =
                    String.length codeAlphabet

                i =
                    modBy n (abs seed)

                next =
                    seed * 1103515245 + 12345
            in
            ( acc ++ String.slice i (i + 1) codeAlphabet, next )
    in
    List.foldl step ( "", abs seed0 + 1 ) (List.range 1 4)


onlineDisplayName : Work -> String
onlineDisplayName model =
    Conn.trimDisplayName model.settings.oname


leaveOnline : Work -> ( Work, Cmd Msg )
leaveOnline model =
    let
        leaveCmd =
            case Conn.role (wire model).connection of
                Just Host ->
                    Cmd.batch
                        [ Ports.peerCmd Host.encodeClosedSt
                        , Task.succeed () |> Task.perform (\_ -> PeerLeaveAfterClosed)
                        ]

                Just Guest ->
                    Ports.peerCmd Conn.encodeLeave

                Nothing ->
                    Cmd.none

        lobby =
            Lobby.init { oname = model.settings.oname, seed = model.seed }

        nextScreen =
            if Screen.isLobby model.screen then
                Screen.quit (setupFromWork { model | mode = Setup.Local }) model.screen
                    |> Maybe.withDefault (Screen.setup (setupFromWork { model | mode = Setup.Local }))

            else
                Screen.enterLobby lobby model.screen
                    |> Maybe.withDefault (Screen.setup (setupFromWork { model | mode = Setup.Local }))
    in
    ( { model
        | host = Host.init
        , guest = Guest.init
        , screen = nextScreen
        , mode =
            if Screen.isLobby nextScreen then
                Setup.Online

            else
                Setup.Local
        , paused = False
        , menuOpen = False
        , scheduleId = model.scheduleId + 1
        , log = []
        , afkLeft = Nothing
        , swapSel = Nothing
        , winnerName = Nothing
        , fxOverlay = Fx.emptyOverlay
        , slapId = Nothing
      }
    , leaveCmd
    )


beginOnlineMatch : Work -> ( Work, Cmd Msg )
beginOnlineMatch model =
    -- Lobby.update StartMatch already stepped Connection to InMatch.
    if not (isOnlineHost model && Conn.isInMatch (wire model).connection) then
        ( model, Cmd.none )

    else
        let
            peers =
                Conn.peers (wire model).connection

            me =
                peers
                    |> List.filter .sameTab
                    |> List.head
                    |> Maybe.map .peer

            plans =
                Host.lobbySeatPlans
                    { me = me
                    , myName = onlineDisplayName model
                    , peers = peers
                    , cpuCount = model.host.cpuFill
                    , cpuNames = Settings.cpuNames
                    }

            n =
                List.length plans
        in
        if n < 2 then
            ( mapWire (\w -> { w | onlineStatus = "Servono almeno 2 posti al tavolo." }) model, Cmd.none )

        else
            let
                h =
                    model.host

                base =
                    { model
                        | menuOpen = False
                        , host =
                            { h
                                | bindings = Host.bindingsFromPlans plans
                                , lastSent = 0
                            }
                    }
                        |> mapWire (\w -> { w | onlineStatus = "" })

                result =
                    HostTable.begin (hostConfig base)
                        { plans = plans
                        , seed = model.seed
                        , minSeconds = model.settings.min
                        , scheduleId = model.scheduleId
                        , fxGen = model.fxGen
                        }
            in
            applyHostEnter base result


rematchOnline : Work -> ( Work, Cmd Msg )
rematchOnline model =
    case ( isOnlineHost model, Screen.match model.screen ) of
        ( True, Just m ) ->
            let
                present =
                    Conn.peers (wire model).connection |> List.map .peer

                plans =
                    Host.rematchPlans
                        (List.map .name (Match.seats m))
                        model.host.bindings
                        (Match.seats m)
                        present

                h =
                    model.host

                base =
                    { model
                        | menuOpen = False
                        , host =
                            { h
                                | bindings = Host.bindingsFromPlans plans
                                , lastSent = 0
                            }
                    }

                result =
                    HostTable.rematch (hostConfig base)
                        { plans = plans
                        , seed = model.seed
                        , minSeconds = model.settings.min
                        , scheduleId = model.scheduleId
                        , fxGen = model.fxGen
                        }
                        m
            in
            applyHostRematch base result

        _ ->
            ( model, Cmd.none )


broadcastHost : Work -> ( Work, Cmd Msg )
broadcastHost model =
    case ( isOnlineHost model, Screen.match model.screen ) of
        ( True, Just m ) ->
            let
                h =
                    model.host

                ( snap, seq1 ) =
                    Host.makeSnapshot
                        { match = m
                        , bindings = h.bindings
                        , episode = h.episode
                        , seq = h.seq
                        , tk = Settings.speedToString model.settings.tk
                        , tLeft = model.tLeft
                        , paused = model.paused
                        , pauseSeat = h.pauseSeat
                        , modal = model.menuOpen || Match.prompt m /= Nothing
                        , log = model.log
                        , afkLeft = model.afkLeft
                        , waitSeq = h.waitSeq
                        , fx = h.fxq
                        , go =
                            if Match.isOver m then
                                Just
                                    { w = Maybe.withDefault "Nessuno" model.winnerName
                                    , rank = List.map .name (Match.seats m)
                                    , st = ""
                                    }

                            else
                                Nothing
                        }

                next =
                    { model | host = { h | seq = seq1, fxq = [] } }
            in
            ( next
            , Cmd.batch
                [ Ports.peerCmd (Host.encodeEmitSt snap)
                , Task.perform (\p -> HostMarkSent (toFloat (Time.posixToMillis p))) Time.now
                ]
            )

        _ ->
            ( model, Cmd.none )


markHostSent : Float -> Work -> Work
markHostSent nowMs model =
    let
        h =
            model.host
    in
    { model | host = { h | lastSent = nowMs } }


hostHeartbeat : Float -> Work -> ( Work, Cmd Msg )
hostHeartbeat nowMs model =
    if isOnlineHost model && Screen.match model.screen /= Nothing then
        if model.host.lastSent == 0 || nowMs - model.host.lastSent > 900 then
            broadcastHost model

        else
            ( model, Cmd.none )

    else
        ( model, Cmd.none )


handlePeerMsg : Decode.Value -> Work -> ( Work, Cmd Msg )
handlePeerMsg value model =
    case Decode.decodeValue (Decode.field "t" Decode.string) value of
        Ok "act" ->
            if isOnlineHost model then
                case Decode.decodeValue Host.decodeActMsg value of
                    Ok msg ->
                        handleHostAct msg.peer msg.action model

                    Err _ ->
                        ( model, Cmd.none )

            else
                ( model, Cmd.none )

        Ok "st" ->
            if isOnlineGuest model then
                handleGuestSt value model

            else
                case Decode.decodeValue Conn.decodePeerEvent value of
                    Ok SnapshotClosed ->
                        guestTableClosed "Tavolo chiuso." model

                    _ ->
                        ( model, Cmd.none )

        Ok "peers" ->
            handlePeersWire value model

        _ ->
            case Decode.decodeValue Conn.decodePeerEvent value of
                Err _ ->
                    ( model, Cmd.none )

                Ok event ->
                    case event of
                        JoinFailed err ->
                            handleJoinFailed err model

                        Joined peerId ->
                            case Conn.step (Joined peerId) (wire model).connection of
                                Just lobbyConn ->
                                    ( mapWire
                                        (\w ->
                                            { w
                                                | connection = lobbyConn
                                                , onlineStatus = ""
                                                , hostRetries = 0
                                            }
                                        )
                                        model
                                    , Task.perform (\p -> PublishPresence (toFloat (Time.posixToMillis p))) Time.now
                                    )

                                Nothing ->
                                    ( model, Cmd.none )

                        PeersChanged list ->
                            case Conn.step (PeersChanged list) (wire model).connection of
                                Just next ->
                                    syncHostWatch (mapWire (\w -> { w | connection = next }) model) list

                                Nothing ->
                                    ( model, Cmd.none )

                        Leave ->
                            case
                                Conn.step Leave (wire model).connection
                                    |> Maybe.andThen (Conn.step Reset)
                            of
                                Just idleConn ->
                                    ( mapWire
                                        (\w ->
                                            { w
                                                | connection = idleConn
                                                , onlineStatus = ""
                                            }
                                        )
                                        { model | host = Host.init, guest = Guest.init }
                                    , Cmd.none
                                    )

                                Nothing ->
                                    ( model, Cmd.none )

                        HostDeparted ->
                            guestTableClosed "Il banco ha lasciato la partita." model

                        SnapshotClosed ->
                            guestTableClosed "Tavolo chiuso." model

                        _ ->
                            ( model, Cmd.none )


handleGuestSt : Decode.Value -> Work -> ( Work, Cmd Msg )
handleGuestSt value model =
    case Decode.decodeValue Guest.decodeStMsg value of
        Err _ ->
            ( model, Cmd.none )

        Ok msg ->
            let
                fromHost =
                    case Conn.hostPeer (wire model).connection of
                        Just hp ->
                            msg.peer == hp

                        Nothing ->
                            True
            in
            if not fromHost then
                ( model, Cmd.none )

            else
                case GuestTable.apply msg.snap (guestConfig model) model.guest (guestState model) of
                    GuestTable.Closed ->
                        guestTableClosed "Tavolo chiuso." model

                    GuestTable.Ignored ->
                        ( model, Cmd.none )

                    GuestTable.Invalid ->
                        ( model, Cmd.none )

                    GuestTable.Applied g1 st1 effects ->
                        let
                            conn1 =
                                if Conn.isLobby (wire model).connection then
                                    Conn.step MatchStarted (wire model).connection |> Maybe.withDefault (wire model).connection

                                else
                                    (wire model).connection

                            modelWire =
                                mapWire
                                    (\w ->
                                        { w
                                            | connection = conn1
                                            , onlineStatus = ""
                                        }
                                    )
                                    model

                            bag =
                                workBag modelWire

                            base =
                                { modelWire
                                    | screen =
                                        Screen.syncGuest msg.snap bag modelWire.screen
                                            |> Maybe.withDefault modelWire.screen
                                }

                            ( m2, cmd ) =
                                applyGuest base ( g1, st1, effects )
                        in
                        ( m2, cmd )


guestTableClosed : String -> Work -> ( Work, Cmd Msg )
guestTableClosed status model =
    let
        toLobby conn status_ =
            let
                lobby0 =
                    Lobby.init { oname = model.settings.oname, seed = model.seed }

                lobby1 =
                    { lobby0
                        | connection = conn
                        , onlineStatus = status_
                        , onlineCode = (wire model).onlineCode
                        , hostGoneCheck = (wire model).hostGoneCheck + 1
                        , remoteHostId = Nothing
                        , hostGoneArmed = False
                        , guest = Guest.init
                    }

                screen =
                    if Screen.isLobby model.screen then
                        Screen.mapLobby (\_ -> lobby1) model.screen

                    else
                        case Screen.enterLobby lobby1 model.screen of
                            Just s ->
                                s

                            Nothing ->
                                Screen.setup Setup.init
                                    |> Screen.enterLobby lobby1
                                    |> Maybe.withDefault (Screen.setup Setup.init)
            in
            { model
                | guest = Guest.init
                , host = Host.init
                , screen = screen
                , mode = Setup.Online
                , paused = False
                , menuOpen = False
                , scheduleId = model.scheduleId + 1
                , fxOverlay = Fx.emptyOverlay
            }
    in
    case Conn.step HostDeparted (wire model).connection of
        Just gone ->
            ( toLobby gone status, Cmd.none )

        Nothing ->
            case Conn.step SnapshotClosed (wire model).connection of
                Just gone ->
                    ( toLobby gone status, Cmd.none )

                Nothing ->
                    ( toLobby (wire model).connection status, Cmd.none )


handlePeersWire : Decode.Value -> Work -> ( Work, Cmd Msg )
handlePeersWire value model =
    case Decode.decodeValue Host.decodePeersDelta value of
        Err _ ->
            case Decode.decodeValue Conn.decodePeerEvent value of
                Ok (PeersChanged list) ->
                    case Conn.step (PeersChanged list) (wire model).connection of
                        Just next ->
                            syncHostWatch (mapWire (\w -> { w | connection = next }) model) list

                        Nothing ->
                            ( model, Cmd.none )

                _ ->
                    ( model, Cmd.none )

        Ok delta ->
            case Conn.step (PeersChanged delta.peers) (wire model).connection of
                Nothing ->
                    ( model, Cmd.none )

                Just conn1 ->
                    let
                        base =
                            mapWire (\w -> { w | connection = conn1 }) model
                    in
                    if isOnlineHost base && Conn.isInMatch conn1 then
                        applyHostPresence delta.left delta.rejoining base

                    else
                        let
                            h =
                                base.host

                            cpu =
                                max 0 (min h.cpuFill (10 - List.length delta.peers))

                            withCpu =
                                { base | host = { h | cpuFill = cpu } }
                        in
                        syncHostWatch withCpu delta.peers


{-| Guest: 5s debounce after peer list loses remote host → HostDeparted.
-}
syncHostWatch : Work -> List Conn.PeerInfo -> ( Work, Cmd Msg )
syncHostWatch model peers =
    if not (isOnlineGuest model) then
        ( model, Cmd.none )

    else if Conn.hostPresent peers then
        let
            hid =
                peers
                    |> List.filter (\p -> p.role == Just "host" && not p.sameTab)
                    |> List.head
                    |> Maybe.map .peer
        in
        ( mapWire
            (\w ->
                { w
                    | remoteHostId = hid
                    , hostGoneArmed = False
                    , hostGoneCheck = w.hostGoneCheck + 1
                }
            )
            model
        , Cmd.none
        )

    else if (wire model).remoteHostId /= Nothing && not (wire model).hostGoneArmed then
        let
            token =
                (wire model).hostGoneCheck + 1
        in
        ( mapWire (\w -> { w | hostGoneArmed = True, hostGoneCheck = token }) model
        , Process.sleep 5000 |> Task.perform (\_ -> HostGoneCheck token)
        )

    else
        ( model, Cmd.none )


applyHostPresence : List String -> List { peer : String, name : String, sameTab : Bool } -> Work -> ( Work, Cmd Msg )
applyHostPresence left rejoining model =
    case Screen.match model.screen of
        Nothing ->
            ( model, Cmd.none )

        Just m0 ->
            let
                afterLeft =
                    List.foldl
                        (\peerId acc ->
                            case Host.seatLeft peerId acc.bindings acc.match of
                                Nothing ->
                                    acc

                                Just out ->
                                    { bindings = out.bindings
                                    , match = out.match
                                    , logs = pushLog out.log acc.logs
                                    , needResolve = acc.needResolve || out.resolvePrompt
                                    , needClear = acc.needClear || out.clearWait
                                    }
                        )
                        { bindings = model.host.bindings
                        , match = m0
                        , logs = model.log
                        , needResolve = False
                        , needClear = False
                        }
                        left

                afterBack =
                    List.foldl
                        (\info ( bindings, match, logs ) ->
                            case Host.seatBack info bindings match of
                                Nothing ->
                                    ( bindings, match, logs )

                                Just out ->
                                    let
                                        nm =
                                            Session.seatName out.match out.seat
                                    in
                                    ( out.bindings, out.match, pushLog (nm ++ " è tornato al tavolo.") logs )
                        )
                        ( afterLeft.bindings, afterLeft.match, afterLeft.logs )
                        rejoining

                ( b2, m2, logs2 ) =
                    afterBack

                m3 =
                    if afterLeft.needResolve then
                        Match.autoResolve m2

                    else
                        m2

                m4 =
                    if afterLeft.needClear then
                        { m3 | waiting = False }

                    else
                        m3

                h =
                    model.host

                next =
                    { model
                        | host = { h | bindings = b2 }
                        , log = logs2
                    }

                reschedule =
                    if afterLeft.needClear && not model.paused then
                        True

                    else
                        afterLeft.needResolve || afterLeft.needClear
            in
            if b2 /= model.host.bindings || m4 /= m0 then
                applyHost next
                    (HostTable.update (HostTable.Commit m4 reschedule)
                        (hostConfig next)
                        m0
                        (hostState next)
                    )

            else
                ( next, Cmd.none )


handleHostAct : String -> Protocol.Action -> Work -> ( Work, Cmd Msg )
handleHostAct peer action model =
    case Screen.match model.screen of
        Nothing ->
            ( model, Cmd.none )

        Just m ->
            case Host.seatForPeer peer model.host.bindings m of
                Nothing ->
                    ( model, Cmd.none )

                Just seat ->
                    let
                        intent =
                            Host.interpretAct action
                                { seat = seat
                                , waiting = Match.isWaiting m
                                , next = Match.nextSeat m
                                , waitSeq = model.host.waitSeq
                                , promptSeat = Session.promptSeat m
                                }
                    in
                    case intent of
                        Host.Ignore ->
                            ( model, Cmd.none )

                        Host.DoTap ->
                            if model.paused || model.menuOpen || Match.isOver m then
                                ( model, Cmd.none )

                            else
                                applyHost model
                                    (HostTable.update HostTable.HumanTap (hostConfig model) m (hostState model))

                        Host.DoAnswer ans ->
                            hostAnswer ans model

                        Host.DoPause ->
                            if model.paused || Match.isOver m || model.menuOpen then
                                ( model, Cmd.none )

                            else
                                let
                                    ( m2, cmd ) =
                                        applyHost model
                                            (HostTable.update (HostTable.Pause { pauseSeat = seat })
                                                (hostConfig model)
                                                m
                                                (hostState model)
                                            )
                                in
                                ( { m2 | menuOpen = True, motion = animateModal m2.motion }, cmd )

                        Host.DoResume ->
                            if model.paused && model.host.pauseSeat == seat then
                                applyHost { model | menuOpen = False }
                                    (HostTable.update (HostTable.Resume False)
                                        (hostConfig { model | menuOpen = False })
                                        m
                                        (hostState model)
                                    )

                            else
                                ( model, Cmd.none )

                        Host.DoAuto on ->
                            let
                                h =
                                    model.host

                                bindings1 =
                                    List.indexedMap
                                        (\i b ->
                                            if i == seat then
                                                { b | auto = on }

                                            else
                                                b
                                        )
                                        h.bindings

                                next =
                                    { model | host = { h | bindings = bindings1 } }

                                nm =
                                    Session.seatName m seat

                                logged =
                                    { next
                                        | log =
                                            pushLog
                                                (if on then
                                                    nm ++ ": autoplay attivo."

                                                 else
                                                    nm ++ ": autoplay spento."
                                                )
                                                model.log
                                    }
                            in
                            if on then
                                case HostTable.update HostTable.AutoKick (hostConfig logged) m (hostState logged) of
                                    ( _, _, [] ) ->
                                        broadcastHost logged

                                    triple ->
                                        applyHost logged triple

                            else
                                broadcastHost logged


handleJoinFailed : String -> Work -> ( Work, Cmd Msg )
handleJoinFailed err model =
    case ( Conn.role (wire model).connection, err ) of
        ( Just Host, "taken" ) ->
            if (wire model).hostRetries < 3 then
                let
                    ( code, seed1 ) =
                        randomCode model.seed

                    name =
                        onlineDisplayName model

                    next =
                        mapWire
                            (\w ->
                                { w
                                    | onlineCode = code
                                    , hostRetries = w.hostRetries + 1
                                    , onlineStatus = "Mi collego al tavolo…"
                                    , connection =
                                        Conn.step (StartJoin Host code name) Conn.idle
                                            |> Maybe.withDefault w.connection
                                }
                            )
                            { model | seed = seed1 }
                in
                ( next, Ports.peerCmd (Conn.encodeJoin Host code name) )

            else
                resetJoin model "Non riesco a creare il tavolo, riprova tra poco."

        ( _, "nohost" ) ->
            resetJoin model "Nessun tavolo aperto con questo codice. Controlla il codice e che il banco abbia la pagina aperta."

        ( _, "taken" ) ->
            resetJoin model "Codice già in uso, riprova."

        _ ->
            resetJoin model "Non riesco a collegarmi. Controlla la connessione e riprova; se sei su rete mobile, prova col Wi-Fi."


resetJoin : Work -> String -> ( Work, Cmd Msg )
resetJoin model status =
    ( mapWire
        (\w ->
            { w
                | connection = Conn.idle
                , onlineStatus = status
                , hostRetries = 0
            }
        )
        model
    , Cmd.none
    )


persist : Work -> ( Work, Cmd Msg )
persist model =
    ( model, Ports.settingsSave (Settings.encode model.settings) )


settingsMode : Setup.Mode -> Settings -> Settings
settingsMode mode s =
    { s
        | mode =
            case mode of
                Setup.Local ->
                    "local"

                Setup.Online ->
                    "online"
    }


setCount : Int -> Work -> Work
setCount n model =
    { model | settings = Settings.clampRoster n model.settings }


mapPlayer : Int -> (Settings.PlayerSetup -> Settings.PlayerSetup) -> Work -> Work
mapPlayer i f model =
    let
        s =
            model.settings

        players =
            List.indexedMap
                (\j p ->
                    if j == i then
                        f p

                    else
                        p
                )
                s.players
    in
    { model | settings = { s | players = players } }


bumpMin : Int -> Work -> Work
bumpMin delta model =
    let
        s =
            model.settings

        n =
            List.length s.players

        band =
            defaultMin n

        cur =
            Maybe.withDefault band s.min

        next =
            clamp 1 30 (cur + delta)
    in
    { model | settings = { s | min = Just next } }


defaultMin : Int -> Int
defaultMin n =
    if n <= 2 then
        8

    else if n <= 5 then
        10

    else if n <= 8 then
        12

    else
        15

pushLog : String -> List String -> List String
pushLog line log =
    List.take 30 (line :: log)


focusId : String -> Cmd Msg
focusId id =
    Task.attempt (\_ -> FocusNoOp) (Dom.focus id)


withFocus : String -> ( Work, Cmd Msg ) -> ( Work, Cmd Msg )
withFocus id ( model, cmd ) =
    ( model, Cmd.batch [ cmd, focusId id ] )


-- SUBSCRIPTIONS


subscriptions : Model -> Sub Msg
subscriptions model =
    subscriptionsWork (unzip model)


subscriptionsWork : Work -> Sub Msg
subscriptionsWork model =
    Sub.batch
        [ Ports.peerSub PeerMsg
        , Ports.mediaSub (\_ -> MediaIgnored)
        , Ports.settingsLoaded SettingsLoaded
        , case Screen.lobby model.screen of
            Just lobby ->
                Sub.map LobbyMsg (Lobby.subscriptions lobby)

            Nothing ->
                Sub.none
        , if Screen.isTable model.screen || model.paused || (isOnlineGuest model && model.guest.snap /= Nothing) then
            Browser.Events.onAnimationFrameDelta Clock

          else
            Sub.none
        , if isOnlineHost model && Screen.match model.screen /= Nothing then
            Time.every 1000 HostHeartbeat

          else
            Sub.none
        ]



-- VIEW


tableRole : Work -> TableView.Role
tableRole model =
    if isOnlineHost model then
        TableView.Host

    else
        TableView.Local


tableChrome : Work -> TableView.Chrome
tableChrome model =
    { paused = model.paused
    , menuOpen = model.menuOpen
    , tLeft = model.tLeft
    , afkLeft = model.afkLeft
    , slapId = model.slapId
    , log = model.log
    , swapSel = model.swapSel
    , fxOverlay = model.fxOverlay
    , motion = model.motion
    , reducedMotion = model.reducedMotion
    , settings = model.settings
    , role = tableRole model
    , mode = model.mode
    }


tableConfig : Work -> TableView.Config Msg
tableConfig model =
    { humanTap = HumanTap
    , pauseMenu = PauseMenu
    , resume = Resume
    , quitOrLeave =
        if model.mode == Setup.Online then
            LeaveTable

        else
            QuitToSetup
    , pickTarget = PickTarget
    , playDrawn = PlayDrawnCard
    , swapToggle = SwapToggle
    , swapFinish = SwapFinish
    , setSpeed = SetSpeed
    , setAuto = SetAuto
    , motionMsg = MotionMsg
    , seatIsAuto = seatIsAuto model
    }


guestTableConfig : GuestTableView.Config Msg
guestTableConfig =
    { humanTap = HumanTap
    , pauseMenu = PauseMenu
    , resume = Resume
    , leaveTable = LeaveTable
    , pickTarget = PickTarget
    , playDrawn = PlayDrawnCard
    , swapToggle = SwapToggle
    , swapFinish = SwapFinish
    , setAuto = SetAuto
    , guestRequestPause = GuestRequestPause
    , guestDismissMenu = GuestDismissMenu
    , motionMsg = MotionMsg
    }


guestTableState : Work -> Protocol.Snapshot -> GuestTableView.State
guestTableState model snap =
    { snap = snap
    , chrome =
        { displayTl = model.guest.displayTl
        , paused = model.paused
        , menuOpen = model.menuOpen
        , slapId = model.slapId
        , swapSel = model.swapSel
        , fxOverlay = model.fxOverlay
        , motion = model.motion
        , reducedMotion = model.reducedMotion
        , settings = model.settings
        , winnerName = model.winnerName
        }
    , conn =
        { me = Conn.me (wire model).connection
        , code = Conn.code (wire model).connection
        , peersN = List.length (Conn.peers (wire model).connection)
        , onlineCode = (wire model).onlineCode
        }
    }


overMatchConfig : Work -> Over.MatchConfig Msg
overMatchConfig model =
    { rematch = RematchOnline
    , quitOrLeave =
        if model.mode == Setup.Online then
            LeaveTable

        else
            QuitToSetup
    , motionMsg = MotionMsg
    }


overMatchState : Work -> Over.MatchState
overMatchState model =
    { winnerName = model.winnerName
    , match = Screen.match model.screen
    , isHost = isOnlineHost model
    , mode = model.mode
    , fxOverlay = model.fxOverlay
    , motion = model.motion
    , reducedMotion = model.reducedMotion
    , settingsTk = model.settings.tk
    }


overGuestConfig : Over.GuestConfig Msg
overGuestConfig =
    { leaveTable = LeaveTable
    , motionMsg = MotionMsg
    }


overGuestState : Work -> Over.GuestState
overGuestState model =
    let
        snap =
            case Screen.snapshot model.screen of
                Just s ->
                    Just s

                Nothing ->
                    model.guest.snap

        w =
            case snap of
                Just s ->
                    case s.go of
                        Just go ->
                            go.w

                        Nothing ->
                            Maybe.withDefault "Nessuno" model.winnerName

                Nothing ->
                    Maybe.withDefault "Nessuno" model.winnerName

        rank =
            case snap of
                Just s ->
                    case s.go of
                        Just go ->
                            go.rank

                        Nothing ->
                            List.map .n s.pl

                Nothing ->
                    []

        st =
            case snap of
                Just s ->
                    case s.go of
                        Just go ->
                            go.st

                        Nothing ->
                            ""

                Nothing ->
                    ""
    in
    { winner = w
    , rank = rank
    , st = st
    , fxOverlay = model.fxOverlay
    , motion = model.motion
    , reducedMotion = model.reducedMotion
    , settingsTk = model.settings.tk
    }


view : Model -> Html Msg
view model =
    viewWork (unzip model)


viewWork : Work -> Html Msg
viewWork model =
    if Screen.isSetup model.screen then
        Setup.view SetupMsg (setupFromWork model)

    else if Screen.isLobby model.screen then
        case Screen.lobby model.screen of
            Just lobby ->
                Lobby.view LobbyMsg lobby

            Nothing ->
                text ""

    else if Screen.isTable model.screen then
        if isOnlineGuest model then
            case Screen.snapshot model.screen of
                Just snap ->
                    GuestTableView.view guestTableConfig (guestTableState model snap)

                Nothing ->
                    text ""

        else
            case Screen.match model.screen of
                Just m ->
                    TableView.view (tableConfig model) { match = m, chrome = tableChrome model }

                Nothing ->
                    text ""

    else if isOnlineGuest model then
        Over.viewGuest overGuestConfig (overGuestState model)

    else
        Over.viewMatch (overMatchConfig model) (overMatchState model)



animateToast : Transition.AnimState -> Transition.AnimState
animateToast st =
    Transition.animate st <|
        Transition.for "toast"
            >> Transition.duration 320
            >> Opacity.begin
            >> Opacity.from 0
            >> Opacity.to 1
            >> Opacity.end
            >> Scale.begin
            >> Scale.from 0.6
            >> Scale.to 1
            >> Scale.end


animateShout : Transition.AnimState -> Transition.AnimState
animateShout st =
    Transition.animate st <|
        Transition.for "shout"
            >> Transition.duration 420
            >> Opacity.begin
            >> Opacity.from 0
            >> Opacity.to 1
            >> Opacity.end
            >> Scale.begin
            >> Scale.from 0.3
            >> Scale.to 1
            >> Scale.end


animateModal : Transition.AnimState -> Transition.AnimState
animateModal st =
    Transition.animate st <|
        Transition.for "modal"
            >> Transition.duration 280
            >> Opacity.begin
            >> Opacity.from 0
            >> Opacity.to 1
            >> Opacity.end
            >> Scale.begin
            >> Scale.from 0.92
            >> Scale.to 1
            >> Scale.end
