module Main exposing (Work, Msg(..), init, main, update, view)

import Anim.Engine.Transition as Transition
import Anim.Property.Opacity as Opacity
import Anim.Property.Scale as Scale
import Env exposing (Env)
import Screen
import Browser
import Browser.Dom as Dom
import Browser.Events
import Domain.Match as Match
import Html exposing (Html, text)
import Json.Decode as Decode
import Local.Fx as Fx
import Local.Session as Session
import Local.Settings as Settings exposing (Settings, Speed(..))
import Online.Connection as Conn exposing (Connection, Event(..), Role(..))
import Online.Guest as Guest
import Online.Host as Host
import Online.Protocol as Protocol
import Page.Lobby as Lobby
import Page.Setup as Setup
import Page.Table.Guest as GuestTable
import Page.Table.Host as HostTable
import Page.Table.Local as LocalTable
import Ports
import Process
import Task
import Time
import View.Over as Over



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
Online wire session lives on Lobby.Model, Host/Guest page models, or thin PlayBag mirror.
-}
type alias Work =
    { mode : Setup.Mode
    , settings : Settings
    , screen : Screen.Screen
    , seed : Int
    , motion : Transition.AnimState
    , reducedMotion : Bool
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
    | LocalMsg LocalTable.Msg
    | HostMsg HostTable.Msg
    | GuestMsg GuestTable.Msg
    | SettingsLoaded Decode.Value
    | GotSeed Time.Posix
    | SetSpeed Speed
    | SetTk Speed
    | SetAuto Bool
    | SetSound Bool
    | QuitToSetup
    | LeaveTable
    | RematchOnline
    | GuestRequestPause
    | HostHeartbeat Time.Posix
    | PeerMsg Decode.Value
    | PublishPresence Float
    | GuestHiAfterPresence
    | PeerLeaveAfterClosed
    | HostGoneCheck Int
    | MediaIgnored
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


wireFromHost : HostTable.Model -> Wire
wireFromHost h =
    { connection = h.connection
    , onlineCode = h.onlineCode
    , onlineStatus = h.onlineStatus
    , hostRetries = h.hostRetries
    , remoteHostId = h.remoteHostId
    , hostGoneArmed = h.hostGoneArmed
    , hostGoneCheck = h.hostGoneCheck
    }


wireFromGuest : GuestTable.Model -> Wire
wireFromGuest g =
    { connection = g.connection
    , onlineCode = g.onlineCode
    , onlineStatus = g.onlineStatus
    , hostRetries = g.hostRetries
    , remoteHostId = g.remoteHostId
    , hostGoneArmed = g.hostGoneArmed
    , hostGoneCheck = g.hostGoneCheck
    }


wire : Work -> Wire
wire w =
    case Screen.lobby w.screen of
        Just l ->
            wireFromLobby l

        Nothing ->
            case Screen.host w.screen of
                Just h ->
                    wireFromHost h

                Nothing ->
                    case Screen.guest w.screen of
                        Just g ->
                            wireFromGuest g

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


putWireOnHost : Wire -> HostTable.Model -> HostTable.Model
putWireOnHost w h =
    HostTable.withSession
        { connection = w.connection
        , onlineCode = w.onlineCode
        , onlineStatus = w.onlineStatus
        , hostRetries = w.hostRetries
        , remoteHostId = w.remoteHostId
        , hostGoneArmed = w.hostGoneArmed
        , hostGoneCheck = w.hostGoneCheck
        }
        h


putWireOnGuest : Wire -> GuestTable.Model -> GuestTable.Model
putWireOnGuest w g =
    GuestTable.withSession
        { connection = w.connection
        , onlineCode = w.onlineCode
        , onlineStatus = w.onlineStatus
        , hostRetries = w.hostRetries
        , remoteHostId = w.remoteHostId
        , hostGoneArmed = w.hostGoneArmed
        , hostGoneCheck = w.hostGoneCheck
        }
        g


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
                            }
                        )
                        model.screen
            }

        Nothing ->
            let
                screen1 =
                    case Screen.host model.screen of
                        Just h ->
                            Screen.putHost (putWireOnHost w1 h) model.screen

                        Nothing ->
                            case Screen.guest model.screen of
                                Just g ->
                                    Screen.putGuest (putWireOnGuest w1 g) model.screen

                                Nothing ->
                                    model.screen

                screen2 =
                    if Screen.isTable screen1 then
                        Screen.mapTable (\t -> { t | bag = putWireOnBag w1 t.bag }) screen1

                    else if Screen.isOver screen1 then
                        Screen.mapOver (\o -> { o | bag = putWireOnBag w1 o.bag }) screen1

                    else
                        screen1
            in
            { model | screen = screen2 }


unzip : Model -> Work
unzip model =
    let
        bagMode =
            case Screen.table model.screen of
                Just t ->
                    t.bag.mode

                Nothing ->
                    case Screen.over model.screen of
                        Just o ->
                            o.bag.mode

                        Nothing ->
                            Setup.Local

        fromScreen =
            case Screen.lobby model.screen of
                Just l ->
                    let
                        s =
                            model.env.settings
                    in
                    { mode = Setup.Online
                    , settings = { s | oname = l.oname, mode = "online" }
                    , seed = l.seed
                    }

                Nothing ->
                    case Screen.setupModel model.screen of
                        Just s ->
                            { mode = s.mode
                            , settings = s.settings
                            , seed = model.env.seed
                            }

                        Nothing ->
                            { mode = bagMode
                            , settings = model.env.settings
                            , seed = model.env.seed
                            }
    in
    { mode = fromScreen.mode
    , settings = fromScreen.settings
    , screen = model.screen
    , seed = fromScreen.seed
    , motion = model.env.motion
    , reducedMotion = model.env.reducedMotion
    }


workBag : Work -> Screen.PlayBag
workBag w =
    let
        w0 =
            wire w
    in
    { mode = w.mode
    , connection = w0.connection
    , onlineCode = w0.onlineCode
    , onlineStatus = w0.onlineStatus
    , hostRetries = w0.hostRetries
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

        LocalMsg localMsg ->
            handleLocalMsg localMsg model

        HostMsg hostMsg ->
            handleHostMsg hostMsg model

        GuestMsg guestMsg ->
            handleGuestMsg guestMsg model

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
                    setHostSeatAuto auto next0

                save =
                    Ports.settingsSave (Settings.encode next.settings)

                guestAct =
                    if isOnlineGuest model && Screen.isTable model.screen then
                        guestEmit (Protocol.Auto auto)

                    else
                        Cmd.none
            in
            if Screen.isLocalPlay model.screen && auto then
                let
                    ( m2, cmd ) =
                        handleLocalMsg LocalTable.AutoKick next
                in
                ( m2, Cmd.batch [ save, guestAct, cmd ] )

            else if Screen.isHostPlay next.screen then
                if auto then
                    case Screen.host next.screen of
                        Just h0 ->
                            case HostTable.step HostTable.AutoKick (hostPageConfig next) h0 of
                                ( _, [] ) ->
                                    let
                                        ( m2, bcmd ) =
                                            broadcastHost next
                                    in
                                    ( m2, Cmd.batch [ save, guestAct, bcmd ] )

                                ( h1, effects ) ->
                                    let
                                        ( m2, cmd ) =
                                            applyHostEffects next (Just h0) h1 effects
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

        QuitToSetup ->
            if model.mode == Setup.Online then
                leaveOnline model

            else
                ( { model | screen = Screen.setup (setupFromWork model) }
                , Cmd.none
                )

        LeaveTable ->
            leaveOnline model

        RematchOnline ->
            rematchOnline model

        GuestRequestPause ->
            case Screen.guest model.screen of
                Just guest0 ->
                    let
                        ( m2, cmd ) =
                            applyGuestPage model (Just guest0) { guest0 | menuOpen = False } Cmd.none
                    in
                    ( m2, Cmd.batch [ cmd, guestEmit Protocol.Pause ] )

                Nothing ->
                    ( model, Cmd.none )

        HostHeartbeat posix ->
            hostHeartbeat (Time.posixToMillis posix |> toFloat) model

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
        cfg =
            localPageConfig model

        ( localModel, effects ) =
            LocalTable.begin cfg model.seed

        ( local1, cmd ) =
            ( localModel, localEffectsToCmd effects )
    in
    applyLocalPage model Nothing local1 cmd


handleLocalMsg : LocalTable.Msg -> Work -> ( Work, Cmd Msg )
handleLocalMsg localMsg model =
    case Screen.local model.screen of
        Nothing ->
            ( model, Cmd.none )

        Just local0 ->
            let
                ( local1, cmd ) =
                    LocalTable.update localMsg (localPageConfig model) local0
            in
            applyLocalPage model (Just local0) local1 cmd


localPageConfig : Work -> LocalTable.Config
localPageConfig model =
    { settings = model.settings
    , autoForSeat = \i -> seatIsAuto model i
    }


localEffectsToCmd : List LocalTable.Effect -> Cmd LocalTable.Msg
localEffectsToCmd effects =
    effects
        |> List.map
            (\e ->
                case e of
                    LocalTable.Schedule sid ms ->
                        Process.sleep (toFloat ms)
                            |> Task.perform (\_ -> LocalTable.Scheduled sid)

                    LocalTable.Media vals ->
                        vals
                            |> List.map Ports.mediaCmd
                            |> Cmd.batch

                    LocalTable.Focus id ->
                        Task.attempt (\_ -> LocalTable.FocusNoOp) (Dom.focus id)

                    LocalTable.SleepClearFx gen ms ->
                        Process.sleep (toFloat ms)
                            |> Task.perform (\_ -> LocalTable.ClearFx gen)
            )
        |> Cmd.batch


applyLocalPage : Work -> Maybe LocalTable.Model -> LocalTable.Model -> Cmd LocalTable.Msg -> ( Work, Cmd Msg )
applyLocalPage model prevLocal local1 cmd =
    let
        prevPrompt =
            Maybe.andThen (Match.prompt << .match) prevLocal

        promptAppeared =
            prevPrompt == Nothing && Match.prompt local1.match /= Nothing

        over =
            Match.isOver local1.match

        prevOverlay =
            Maybe.map .fxOverlay prevLocal
                |> Maybe.withDefault Fx.emptyOverlay

        overlay =
            local1.fxOverlay

        motion =
            model.motion
                |> (\ms ->
                        if overlay.toast /= Nothing && overlay.toast /= prevOverlay.toast then
                            animateToast ms

                        else
                            ms
                   )
                |> (\ms ->
                        if overlay.shout /= Nothing && overlay.shout /= prevOverlay.shout then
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
                |> (\ms ->
                        let
                            wasOpen =
                                Maybe.map .menuOpen prevLocal |> Maybe.withDefault False
                        in
                        if local1.menuOpen && not wasOpen then
                            animateModal ms

                        else
                            ms
                   )

        putScreen scr =
            case prevLocal of
                Nothing ->
                    Screen.enterLocal local1 (workBag model) scr
                        |> Maybe.withDefault scr

                Just _ ->
                    Screen.syncLocal local1 scr
                        |> Maybe.withDefault (Screen.putLocal local1 scr)

        next =
            { model
                | screen = putScreen model.screen
                , seed = local1.seed
                , motion = motion
            }
    in
    ( next, Cmd.map LocalMsg cmd )



-- HOST PAGE


hostPageConfig : Work -> HostTable.Config
hostPageConfig model =
    { settings = model.settings
    , autoForSeat = \i -> seatIsAuto model i
    }


handleHostMsg : HostTable.Msg -> Work -> ( Work, Cmd Msg )
handleHostMsg hostMsg model =
    case Screen.host model.screen of
        Nothing ->
            ( model, Cmd.none )

        Just host0 ->
            let
                ( host1, cmd ) =
                    HostTable.update hostMsg (hostPageConfig model) host0
            in
            applyHostPage model (Just host0) host1 cmd


applyHostPage : Work -> Maybe HostTable.Model -> HostTable.Model -> Cmd HostTable.Msg -> ( Work, Cmd Msg )
applyHostPage model prevHost host1 cmd =
    let
        prevPrompt =
            Maybe.andThen (Match.prompt << .match) prevHost

        promptAppeared =
            prevPrompt == Nothing && Match.prompt host1.match /= Nothing

        over =
            Match.isOver host1.match

        prevOverlay =
            Maybe.map .fxOverlay prevHost
                |> Maybe.withDefault Fx.emptyOverlay

        overlay =
            host1.fxOverlay

        motion =
            model.motion
                |> (\ms ->
                        if overlay.toast /= Nothing && overlay.toast /= prevOverlay.toast then
                            animateToast ms

                        else
                            ms
                   )
                |> (\ms ->
                        if overlay.shout /= Nothing && overlay.shout /= prevOverlay.shout then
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
                |> (\ms ->
                        let
                            wasOpen =
                                Maybe.map .menuOpen prevHost |> Maybe.withDefault False
                        in
                        if host1.menuOpen && not wasOpen then
                            animateModal ms

                        else
                            ms
                   )

        bag =
            putWireOnBag (wireFromHost host1) (workBag { model | mode = Setup.Online })

        putScreen scr =
            case prevHost of
                Nothing ->
                    Screen.enterHost host1 bag scr
                        |> Maybe.withDefault scr

                Just _ ->
                    Screen.syncHost host1 scr
                        |> Maybe.withDefault (Screen.putHost host1 scr)
                        |> Screen.mapTable (\t -> { t | bag = bag })
                        |> (\s ->
                                if Screen.isOver s || Screen.isOver scr then
                                    Screen.mapOver (\o -> { o | bag = bag }) s

                                else
                                    s
                           )

        next =
            { model
                | screen = putScreen model.screen
                , seed = host1.seed
                , motion = motion
                , mode = Setup.Online
            }
    in
    ( next, Cmd.map HostMsg cmd )


applyHostEffects : Work -> Maybe HostTable.Model -> HostTable.Model -> List HostTable.Effect -> ( Work, Cmd Msg )
applyHostEffects model prevHost host0 effects =
    let
        ( host1, cmd ) =
            HostTable.effectsToCmd (hostPageConfig model) host0 effects
    in
    applyHostPage model prevHost host1 cmd



-- GUEST PAGE


guestPageConfig : Work -> GuestTable.Config
guestPageConfig model =
    { settings = model.settings
    , me = Conn.me (wire model).connection
    }


handleGuestMsg : GuestTable.Msg -> Work -> ( Work, Cmd Msg )
handleGuestMsg guestMsg model =
    case Screen.guest model.screen of
        Nothing ->
            ( model, Cmd.none )

        Just guest0 ->
            let
                ( guest1, cmd ) =
                    GuestTable.update guestMsg (guestPageConfig model) guest0
            in
            applyGuestPage model (Just guest0) guest1 cmd


applyGuestPage : Work -> Maybe GuestTable.Model -> GuestTable.Model -> Cmd GuestTable.Msg -> ( Work, Cmd Msg )
applyGuestPage model prevGuest guest1 cmd =
    let
        prevSnap =
            Maybe.andThen (.guest >> .snap) prevGuest

        promptAppeared =
            case ( prevSnap, guest1.guest.snap ) of
                ( Just old, Just new ) ->
                    old.pr == Nothing && new.pr /= Nothing

                ( Nothing, Just new ) ->
                    new.pr /= Nothing

                _ ->
                    False

        over =
            case guest1.guest.snap of
                Just snap ->
                    snap.ov || snap.go /= Nothing

                Nothing ->
                    False

        prevOverlay =
            Maybe.map .fxOverlay prevGuest
                |> Maybe.withDefault Fx.emptyOverlay

        overlay =
            guest1.fxOverlay

        motion =
            model.motion
                |> (\ms ->
                        if overlay.toast /= Nothing && overlay.toast /= prevOverlay.toast then
                            animateToast ms

                        else
                            ms
                   )
                |> (\ms ->
                        if overlay.shout /= Nothing && overlay.shout /= prevOverlay.shout then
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
                |> (\ms ->
                        let
                            wasOpen =
                                Maybe.map .menuOpen prevGuest |> Maybe.withDefault False
                        in
                        if guest1.menuOpen && not wasOpen then
                            animateModal ms

                        else
                            ms
                   )

        bag =
            putWireOnBag (wireFromGuest guest1) (workBag { model | mode = Setup.Online })

        putScreen scr =
            Screen.syncGuest guest1 bag scr
                |> Maybe.withDefault (Screen.putGuest guest1 scr)

        next =
            { model
                | screen = putScreen model.screen
                , motion = motion
                , mode = Setup.Online
            }
    in
    ( next, Cmd.map GuestMsg cmd )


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
    case Screen.host model.screen of
        Just h ->
            h.bindings
                |> List.drop i
                |> List.head
                |> Maybe.map .auto
                |> Maybe.withDefault False

        Nothing ->
            model.settings.auto


setHostSeatAuto : Bool -> Work -> Work
setHostSeatAuto on model =
    case Screen.host model.screen of
        Nothing ->
            model

        Just h ->
            let
                me =
                    Conn.peers (wire model).connection
                        |> List.filter .sameTab
                        |> List.head
                        |> Maybe.map .peer

                bindings1 =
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
            in
            { model | screen = Screen.putHost { h | bindings = bindings1 } model.screen }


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


sessionFromLobby : Lobby.Model -> HostTable.Session
sessionFromLobby l =
    { connection = l.connection
    , onlineCode = l.onlineCode
    , onlineStatus = l.onlineStatus
    , hostRetries = l.hostRetries
    , remoteHostId = l.remoteHostId
    , hostGoneArmed = l.hostGoneArmed
    , hostGoneCheck = l.hostGoneCheck
    }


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
        | screen = nextScreen
        , mode =
            if Screen.isLobby nextScreen then
                Setup.Online

            else
                Setup.Local
      }
    , leaveCmd
    )


beginOnlineMatch : Work -> ( Work, Cmd Msg )
beginOnlineMatch model =
    case Screen.lobby model.screen of
        Nothing ->
            ( model, Cmd.none )

        Just lobby ->
            if not (isOnlineHost model && Conn.isInMatch lobby.connection) then
                ( model, Cmd.none )

            else
                let
                    peers =
                        Conn.peers lobby.connection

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
                            , cpuCount = lobby.host.cpuFill
                            , cpuNames = Settings.cpuNames
                            }

                    n =
                        List.length plans
                in
                if n < 2 then
                    ( mapWire (\w -> { w | onlineStatus = "Servono almeno 2 posti al tavolo." }) model, Cmd.none )

                else
                    let
                        session =
                            let
                                s0 =
                                    sessionFromLobby lobby
                            in
                            { s0 | onlineStatus = "" }

                        bindings =
                            Host.bindingsFromPlans plans

                        ( host0, effects ) =
                            HostTable.begin (hostPageConfig model)
                                { plans = plans
                                , seed = model.seed
                                , minSeconds = model.settings.min
                                , scheduleId = 0
                                , fxGen = 0
                                }
                                session
                                bindings
                                lobby.host.cpuFill
                    in
                    applyHostEffects model Nothing host0 effects


rematchOnline : Work -> ( Work, Cmd Msg )
rematchOnline model =
    case ( isOnlineHost model, Screen.host model.screen ) of
        ( True, Just host0 ) ->
            let
                present =
                    Conn.peers (wire model).connection |> List.map .peer

                plans =
                    Host.rematchPlans
                        (List.map .name (Match.seats host0.match))
                        host0.bindings
                        (Match.seats host0.match)
                        present

                bindings =
                    Host.bindingsFromPlans plans

                session =
                    HostTable.sessionOf host0

                ( host1, effects ) =
                    HostTable.rematch (hostPageConfig model)
                        { plans = plans
                        , seed = model.seed
                        , minSeconds = model.settings.min
                        , scheduleId = host0.scheduleId
                        , fxGen = host0.fxGen
                        }
                        session
                        bindings
                        host0.cpuFill
                        host0
            in
            applyHostEffects { model | mode = Setup.Online } (Just host0) host1 effects
                |> (\( m, cmd ) ->
                        case Screen.host m.screen of
                            Just h ->
                                let
                                    bag =
                                        putWireOnBag (wireFromHost h) (workBag m)

                                    screen =
                                        Screen.rematchHost h bag m.screen
                                            |> Maybe.withDefault m.screen
                                in
                                ( { m | screen = screen }, cmd )

                            Nothing ->
                                ( m, cmd )
                   )

        _ ->
            ( model, Cmd.none )


broadcastHost : Work -> ( Work, Cmd Msg )
broadcastHost model =
    case Screen.host model.screen of
        Just host0 ->
            applyHostEffects model (Just host0) host0 [ HostTable.Broadcast ]

        Nothing ->
            ( model, Cmd.none )


hostHeartbeat : Float -> Work -> ( Work, Cmd Msg )
hostHeartbeat nowMs model =
    case Screen.host model.screen of
        Just h ->
            if isOnlineHost model then
                if h.lastSent == 0 || nowMs - h.lastSent > 900 then
                    broadcastHost model

                else
                    ( model, Cmd.none )

            else
                ( model, Cmd.none )

        Nothing ->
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
                                        model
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
                let
                    guest0 =
                        case Screen.guest model.screen of
                            Just g ->
                                g

                            Nothing ->
                                case Screen.lobby model.screen of
                                    Just lobby ->
                                        GuestTable.withSession (sessionFromLobby lobby) GuestTable.emptyModel

                                    Nothing ->
                                        GuestTable.withSession
                                            { connection = (wire model).connection
                                            , onlineCode = (wire model).onlineCode
                                            , onlineStatus = (wire model).onlineStatus
                                            , hostRetries = (wire model).hostRetries
                                            , remoteHostId = (wire model).remoteHostId
                                            , hostGoneArmed = (wire model).hostGoneArmed
                                            , hostGoneCheck = (wire model).hostGoneCheck
                                            }
                                            GuestTable.emptyModel
                in
                case GuestTable.apply msg.snap (guestPageConfig model) guest0 of
                    GuestTable.Closed ->
                        guestTableClosed "Tavolo chiuso." model

                    GuestTable.Ignored ->
                        ( model, Cmd.none )

                    GuestTable.Invalid ->
                        ( model, Cmd.none )

                    GuestTable.Applied guest1 effects ->
                        let
                            conn1 =
                                if Conn.isLobby guest1.connection then
                                    Conn.step MatchStarted guest1.connection
                                        |> Maybe.withDefault guest1.connection

                                else
                                    guest1.connection

                            guest2 =
                                { guest1
                                    | connection = conn1
                                    , onlineStatus = ""
                                }

                            cmd =
                                GuestTable.effectsToCmd effects
                        in
                        applyGuestPage model (Screen.guest model.screen) guest2 cmd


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
                | screen = screen
                , mode = Setup.Online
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
                        case Screen.lobby base.screen of
                            Just lobby ->
                                let
                                    h =
                                        lobby.host

                                    cpu =
                                        max 0 (min h.cpuFill (10 - List.length delta.peers))
                                in
                                syncHostWatch
                                    { base
                                        | screen =
                                            Screen.mapLobby
                                                (\_ -> { lobby | host = { h | cpuFill = cpu } })
                                                base.screen
                                    }
                                    delta.peers

                            Nothing ->
                                syncHostWatch base delta.peers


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
    case Screen.host model.screen of
        Nothing ->
            ( model, Cmd.none )

        Just host0 ->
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
                        { bindings = host0.bindings
                        , match = host0.match
                        , logs = host0.log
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

                host1 =
                    { host0 | bindings = b2, match = m2, log = logs2 }

                reschedule =
                    if afterLeft.needClear && not host0.paused then
                        True

                    else
                        afterLeft.needResolve || afterLeft.needClear
            in
            if b2 /= host0.bindings || m4 /= host0.match then
                let
                    ( host2, effects ) =
                        HostTable.step (HostTable.Commit m4 reschedule) (hostPageConfig model) host1
                in
                applyHostEffects model (Just host0) host2 effects

            else
                applyHostPage model (Just host0) host1 Cmd.none


handleHostAct : String -> Protocol.Action -> Work -> ( Work, Cmd Msg )
handleHostAct peer action model =
    case Screen.host model.screen of
        Nothing ->
            ( model, Cmd.none )

        Just host0 ->
            case Host.seatForPeer peer host0.bindings host0.match of
                Nothing ->
                    ( model, Cmd.none )

                Just seat ->
                    let
                        intent =
                            Host.interpretAct action
                                { seat = seat
                                , waiting = Match.isWaiting host0.match
                                , next = Match.nextSeat host0.match
                                , waitSeq = host0.waitSeq
                                , promptSeat = Session.promptSeat host0.match
                                }
                    in
                    case intent of
                        Host.Ignore ->
                            ( model, Cmd.none )

                        Host.DoTap ->
                            if host0.paused || host0.menuOpen || Match.isOver host0.match then
                                ( model, Cmd.none )

                            else
                                handleHostMsg HostTable.HumanTap model

                        Host.DoAnswer ans ->
                            handleHostMsg (HostTable.Answer ans) model

                        Host.DoPause ->
                            if host0.paused || Match.isOver host0.match || host0.menuOpen then
                                ( model, Cmd.none )

                            else
                                handleHostMsg (HostTable.PauseMenu { pauseSeat = seat }) model

                        Host.DoResume ->
                            if host0.paused && host0.pauseSeat == seat then
                                handleHostMsg (HostTable.Resume False) model

                            else
                                ( model, Cmd.none )

                        Host.DoAuto on ->
                            let
                                bindings1 =
                                    List.indexedMap
                                        (\i b ->
                                            if i == seat then
                                                { b | auto = on }

                                            else
                                                b
                                        )
                                        host0.bindings

                                nm =
                                    Session.seatName host0.match seat

                                logged =
                                    { host0
                                        | bindings = bindings1
                                        , log =
                                            pushLog
                                                (if on then
                                                    nm ++ ": autoplay attivo."

                                                 else
                                                    nm ++ ": autoplay spento."
                                                )
                                                host0.log
                                    }
                            in
                            if on then
                                case HostTable.step HostTable.AutoKick (hostPageConfig model) logged of
                                    ( _, [] ) ->
                                        applyHostEffects model (Just host0) logged [ HostTable.Broadcast ]

                                    ( host1, effects ) ->
                                        applyHostEffects model (Just host0) host1 effects

                            else
                                applyHostEffects model (Just host0) logged [ HostTable.Broadcast ]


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
        , case Screen.local model.screen of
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
        , if isOnlineHost model && Screen.host model.screen /= Nothing then
            Time.every 1000 HostHeartbeat

          else
            Sub.none
        ]



-- VIEW


localViewConfig : Work -> LocalTable.ViewConfig Msg
localViewConfig model =
    { toMsg = LocalMsg
    , setSpeed = SetSpeed
    , setAuto = SetAuto
    , quitToSetup = QuitToSetup
    , motionMsg = MotionMsg
    , settings = model.settings
    , motion = model.motion
    , reducedMotion = model.reducedMotion
    , autoForSeat = \i -> seatIsAuto model i
    }


hostViewConfig : Work -> HostTable.ViewConfig Msg
hostViewConfig model =
    { toMsg = HostMsg
    , setSpeed = SetSpeed
    , setAuto = SetAuto
    , leaveTable = LeaveTable
    , motionMsg = MotionMsg
    , settings = model.settings
    , motion = model.motion
    , reducedMotion = model.reducedMotion
    , autoForSeat = \i -> seatIsAuto model i
    }


guestViewConfig : Work -> GuestTable.ViewConfig Msg
guestViewConfig model =
    { toMsg = GuestMsg
    , setAuto = SetAuto
    , leaveTable = LeaveTable
    , guestRequestPause = GuestRequestPause
    , motionMsg = MotionMsg
    , settings = model.settings
    , motion = model.motion
    , reducedMotion = model.reducedMotion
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
    case Screen.local model.screen of
        Just localModel ->
            { winnerName = localModel.winnerName
            , match = Just localModel.match
            , isHost = False
            , mode = Setup.Local
            , fxOverlay = localModel.fxOverlay
            , motion = model.motion
            , reducedMotion = model.reducedMotion
            , settingsTk = model.settings.tk
            }

        Nothing ->
            case Screen.host model.screen of
                Just hostModel ->
                    { winnerName = hostModel.winnerName
                    , match = Just hostModel.match
                    , isHost = True
                    , mode = Setup.Online
                    , fxOverlay = hostModel.fxOverlay
                    , motion = model.motion
                    , reducedMotion = model.reducedMotion
                    , settingsTk = model.settings.tk
                    }

                Nothing ->
                    { winnerName = Nothing
                    , match = Screen.match model.screen
                    , isHost = isOnlineHost model
                    , mode = model.mode
                    , fxOverlay = Fx.emptyOverlay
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
        guestModel =
            Screen.guest model.screen

        snap =
            Screen.snapshot model.screen

        winnerName =
            Maybe.andThen .winnerName guestModel

        w =
            case snap of
                Just s ->
                    case s.go of
                        Just go ->
                            go.w

                        Nothing ->
                            Maybe.withDefault "Nessuno" winnerName

                Nothing ->
                    Maybe.withDefault "Nessuno" winnerName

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

        fxOverlay =
            Maybe.map .fxOverlay guestModel
                |> Maybe.withDefault Fx.emptyOverlay
    in
    { winner = w
    , rank = rank
    , st = st
    , fxOverlay = fxOverlay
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
        case Screen.guest model.screen of
            Just guestModel ->
                GuestTable.view (guestViewConfig model) guestModel

            Nothing ->
                case Screen.local model.screen of
                    Just localModel ->
                        LocalTable.view (localViewConfig model) localModel

                    Nothing ->
                        case Screen.host model.screen of
                            Just hostModel ->
                                HostTable.view (hostViewConfig model) hostModel

                            Nothing ->
                                text ""

    else if Screen.isGuestPlay model.screen then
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
