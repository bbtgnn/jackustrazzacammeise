module Main exposing (Model, Msg(..), Mode(..), init, main, update, view)

import Anim.Engine.Transition as Transition
import Anim.Property.Opacity as Opacity
import Anim.Property.Scale as Scale
import App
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
import Ports
import Process
import Task
import Time
import View.GuestTable as GuestTableView
import View.Over as Over
import View.Setup as Setup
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


type Mode
    = Local
    | Online


type alias Model =
    { mode : Mode
    , settings : Settings
    , app : App.App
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
    , connection : Connection
    , onlineCode : String
    , onlineStatus : String
    , hostRetries : Int
    , host : Host.HostState
    , guest : Guest.GuestState
    , remoteHostId : Maybe String
    , hostGoneArmed : Bool
    , hostGoneCheck : Int
    }


type Msg
    = SetMode Mode
    | SettingsLoaded Decode.Value
    | GotSeed Time.Posix
    | IncPlayers
    | DecPlayers
    | NameInput Int String
    | ToggleCpu Int
    | SetSpeed Speed
    | SetTk Speed
    | SetAuto Bool
    | SetSound Bool
    | IncMin
    | DecMin
    | StartMatch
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
    | OnlineNameInput String
    | OnlineCodeInput String
    | CreateTable
    | JoinTable
    | LeaveTable
    | IncOnlineCpu
    | DecOnlineCpu
    | StartOnlineMatch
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
    ( { mode = Local
      , settings = Settings.defaults
      , app = App.setup
      , log = []
      , paused = False
      , menuOpen = False
      , tLeft = 0
      , scheduleId = 0
      , afkLeft = Nothing
      , swapSel = Nothing
      , winnerName = Nothing
      , seed = 1
      , fxOverlay = Fx.emptyOverlay
      , fxGen = 0
      , slapId = Nothing
      , motion =
            Transition.init
                [ Opacity.init "toast" 0
                , Opacity.init "shout" 0
                , Opacity.init "modal" 1
                , Scale.init "toast" 1
                , Scale.init "shout" 1
                , Scale.init "modal" 1
                ]
      , reducedMotion = flags.reducedMotion
      , connection = Conn.idle
      , onlineCode = ""
      , onlineStatus = ""
      , hostRetries = 0
      , host = Host.init
      , guest = Guest.init
      , remoteHostId = Nothing
      , hostGoneArmed = False
      , hostGoneCheck = 0
      }
    , Cmd.batch
        [ Ports.settingsLoad ()
        , Task.perform GotSeed Time.now
        ]
    )



-- UPDATE


update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    case msg of
        SetMode mode ->
            persist { model | mode = mode, settings = setMode mode model.settings }

        SettingsLoaded value ->
            case Decode.decodeValue Settings.decoder value of
                Ok s ->
                    ( { model
                        | settings = Settings.clampRoster (List.length s.players) s
                        , mode =
                            if s.mode == "online" then
                                Online

                            else
                                Local
                      }
                    , Cmd.none
                    )

                Err _ ->
                    ( model, Cmd.none )

        GotSeed posix ->
            ( { model | seed = Time.posixToMillis posix }, Cmd.none )

        IncPlayers ->
            persist (setCount (List.length model.settings.players + 1) model)

        DecPlayers ->
            persist (setCount (List.length model.settings.players - 1) model)

        NameInput i name ->
            persist (mapPlayer i (\p -> { p | name = String.left 12 name }) model)

        ToggleCpu i ->
            persist (mapPlayer i (\p -> { p | cpu = not p.cpu }) model)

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
                    if isOnlineGuest model && App.isTable model.app then
                        guestEmit (Protocol.Auto auto)

                    else
                        Cmd.none
            in
            if App.isLocalPlay model.app && auto then
                case App.match model.app of
                    Just m ->
                        let
                            ( m2, cmd ) =
                                applyLocal next
                                    (Table.update Table.AutoKick (localConfig next) m (localState next))
                        in
                        ( m2, Cmd.batch [ save, guestAct, cmd ] )

                    Nothing ->
                        ( next, Cmd.batch [ save, guestAct ] )

            else if App.isHostPlay next.app then
                -- Mirror peer DoAuto: binding/`au` changes Broadcast even when AutoKick is a no-op.
                if auto then
                    case App.match next.app of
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

        IncMin ->
            persist (bumpMin 1 model)

        DecMin ->
            persist (bumpMin -1 model)

        StartMatch ->
            if model.mode /= Local then
                ( model, Cmd.none )

            else
                beginMatch model

        HumanTap ->
            if isOnlineGuest model then
                applyGuest model
                    (GuestTable.update GuestTable.HumanTap (guestConfig model) model.guest (guestState model))

            else if App.isLocalPlay model.app then
                case App.match model.app of
                    Just m ->
                        applyLocal model
                            (Table.update Table.HumanTap (localConfig model) m (localState model))

                    Nothing ->
                        ( model, Cmd.none )

            else if App.isHostPlay model.app then
                case App.match model.app of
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

            else if App.isLocalPlay model.app then
                case App.match model.app of
                    Just m ->
                        applyLocal model
                            (Table.update (Table.Scheduled sid) (localConfig model) m (localState model))

                    Nothing ->
                        ( model, Cmd.none )

            else if App.isHostPlay model.app then
                case App.match model.app of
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

            else if App.isLocalPlay model.app then
                case App.match model.app of
                    Just m ->
                        applyLocal model
                            (Table.update (Table.Clock dt) (localConfig model) m (localState model))

                    Nothing ->
                        ( model, Cmd.none )

            else if App.isHostPlay model.app then
                case App.match model.app of
                    Just m ->
                        applyHost model
                            (HostTable.update (HostTable.Clock dt) (hostConfig model) m (hostState model))

                    Nothing ->
                        ( model, Cmd.none )

            else
                ( model, Cmd.none )

        PauseMenu ->
            if isOnlineGuest model then
                if not (App.isTable model.app) || model.guest.snap == Nothing then
                    ( model, Cmd.none )

                else
                    ( { model | menuOpen = True, motion = animateModal model.motion }
                    , focusId (Ui.dialogSpec "pause-title").focusId
                    )

            else if not (App.isTable model.app) || App.match model.app == Nothing then
                ( model, Cmd.none )

            else if model.paused then
                ( { model | menuOpen = True }
                , focusId (Ui.dialogSpec "pause-title").focusId
                )

            else if App.isHostPlay model.app then
                case App.match model.app of
                    Just m ->
                        let
                            pauseSeat =
                                Conn.peers model.connection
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

            else if App.isLocalPlay model.app then
                case App.match model.app of
                    Just m ->
                        applyLocal { model | menuOpen = False }
                            (Table.update (Table.Resume False) (localConfig { model | menuOpen = False }) m (localState model))
                            |> withFocus Ui.pauseFocusRestore

                    Nothing ->
                        ( { model | menuOpen = False }, Cmd.none )

            else if App.isHostPlay model.app then
                case App.match model.app of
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
            if model.mode == Online then
                leaveOnline model

            else
                ( { model
                    | app = App.setup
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

            else if App.isLocalPlay model.app then
                localAnswer (PickFromTarget idx) model

            else
                hostAnswer (PickFromTarget idx) model

        PlayDrawnCard idx ->
            if isOnlineGuest model then
                ( model, guestEmit (Protocol.Reg idx) )

            else if App.isLocalPlay model.app then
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

                        else if App.isLocalPlay model.app then
                            localAnswer (SwapSeats a j) { model | swapSel = Nothing }

                        else
                            hostAnswer (SwapSeats a j) { model | swapSel = Nothing }

        SwapFinish ->
            if isOnlineGuest model then
                ( { model | swapSel = Nothing }, guestEmit Protocol.Done )

            else if App.isLocalPlay model.app then
                localAnswer Done { model | swapSel = Nothing }

            else
                hostAnswer Done { model | swapSel = Nothing }

        FocusNoOp ->
            ( model, Cmd.none )

        OnlineNameInput name ->
            persist
                { model
                    | settings =
                        let
                            s =
                                model.settings
                        in
                        { s | oname = String.left 12 name }
                }

        OnlineCodeInput code ->
            ( { model | onlineCode = String.left 4 (String.toLower code) }, Cmd.none )

        CreateTable ->
            beginOnline Host model

        JoinTable ->
            let
                code =
                    String.toLower (String.trim model.onlineCode)
            in
            if String.length code /= 4 then
                ( { model | onlineStatus = "Il codice è di 4 caratteri, lo trovi sul telefono di chi ha creato il tavolo." }, Cmd.none )

            else
                beginOnline Guest { model | onlineCode = code }

        LeaveTable ->
            leaveOnline model

        IncOnlineCpu ->
            if isOnlineHost model && Conn.isLobby model.connection then
                let
                    h =
                        model.host

                    nPeers =
                        List.length (Conn.peers model.connection)

                    cpu =
                        min (10 - nPeers) (h.cpuFill + 1)
                in
                ( { model | host = { h | cpuFill = max 0 cpu } }, Cmd.none )

            else
                ( model, Cmd.none )

        DecOnlineCpu ->
            if isOnlineHost model && Conn.isLobby model.connection then
                let
                    h =
                        model.host
                in
                ( { model | host = { h | cpuFill = max 0 (h.cpuFill - 1) } }, Cmd.none )

            else
                ( model, Cmd.none )

        StartOnlineMatch ->
            beginOnlineMatch model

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
            handlePeerMsg value model

        PublishPresence t ->
            case Conn.role model.connection of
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
            ( model, Ports.peerCmd Conn.encodeLeave )

        HostGoneCheck token ->
            if token /= model.hostGoneCheck || not model.hostGoneArmed then
                ( model, Cmd.none )

            else if Conn.hostPresent (Conn.peers model.connection) then
                ( { model | hostGoneArmed = False }, Cmd.none )

            else
                guestTableClosed "Il banco ha lasciato la partita."
                    { model
                        | hostGoneArmed = False
                        , remoteHostId = Nothing
                    }

        MediaIgnored ->
            ( model, Cmd.none )

        FxClear gen ->
            if App.isLocalPlay model.app then
                case App.match model.app of
                    Just m ->
                        applyLocal model
                            (Table.update (Table.ClearFx gen) (localConfig model) m (localState model))

                    Nothing ->
                        if gen /= model.fxGen then
                            ( model, Cmd.none )

                        else
                            ( { model | fxOverlay = Fx.emptyOverlay }, Cmd.none )

            else if App.isHostPlay model.app then
                case App.match model.app of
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



-- MATCH FLOW


beginMatch : Model -> ( Model, Cmd Msg )
beginMatch model =
    let
        ( m0, st, effects ) =
            Table.begin (localConfig model)
    in
    applyLocalEnter { model | menuOpen = False } ( m0, st, effects )


localConfig : Model -> Table.Config
localConfig model =
    { settings = model.settings
    , menuOpen = model.menuOpen
    , seed = model.seed
    , scheduleId = model.scheduleId
    , fxGen = model.fxGen
    , autoForSeat = \i -> seatIsAuto model i
    }


localState : Model -> Table.State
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


localAnswer : Answer -> Model -> ( Model, Cmd Msg )
localAnswer ans model =
    case App.match model.app of
        Just m ->
            applyLocal model
                (Table.update (Table.Answer ans) (localConfig model) m (localState model))

        Nothing ->
            ( model, Cmd.none )


applyLocalEnter : Model -> ( Match.Match, Table.State, List Table.Effect ) -> ( Model, Cmd Msg )
applyLocalEnter model ( m, st, effects ) =
    applyLocalWith
        (\app -> App.enterLocal m app |> Maybe.withDefault app)
        model
        ( m, st, effects )


applyLocal : Model -> ( Match.Match, Table.State, List Table.Effect ) -> ( Model, Cmd Msg )
applyLocal model ( m, st, effects ) =
    applyLocalWith
        (\app -> App.syncMatch m app |> Maybe.withDefault (App.putMatch m app))
        model
        ( m, st, effects )


applyLocalWith :
    (App.App -> App.App)
    -> Model
    -> ( Match.Match, Table.State, List Table.Effect )
    -> ( Model, Cmd Msg )
applyLocalWith putApp model ( m, st, effects ) =
    let
        prevPrompt =
            App.match model.app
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
                        if promptAppeared || (over && not (App.isOver model.app)) then
                            animateModal ms

                        else
                            ms
                   )

        next =
            { model
                | app = putApp model.app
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


hostConfig : Model -> HostTable.Config
hostConfig model =
    { settings = model.settings
    , menuOpen = model.menuOpen
    , bindings = model.host.bindings
    , autoForSeat = \i -> seatIsAuto model i
    }


hostState : Model -> HostTable.State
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


hostAnswer : Answer -> Model -> ( Model, Cmd Msg )
hostAnswer ans model =
    case App.match model.app of
        Just m ->
            applyHost model
                (HostTable.update (HostTable.Answer ans) (hostConfig model) m (hostState model))

        Nothing ->
            ( model, Cmd.none )


applyHostEnter : Model -> ( Match.Match, HostTable.State, List HostTable.Effect ) -> ( Model, Cmd Msg )
applyHostEnter model result =
    applyHostWith
        (\app m -> App.enterHost m app |> Maybe.withDefault app)
        model
        result


applyHostRematch : Model -> ( Match.Match, HostTable.State, List HostTable.Effect ) -> ( Model, Cmd Msg )
applyHostRematch model result =
    applyHostWith
        (\app m -> App.rematchHost m app |> Maybe.withDefault app)
        model
        result


applyHost : Model -> ( Match.Match, HostTable.State, List HostTable.Effect ) -> ( Model, Cmd Msg )
applyHost model result =
    applyHostWith
        (\app m -> App.syncMatch m app |> Maybe.withDefault (App.putMatch m app))
        model
        result


applyHostWith :
    (App.App -> Match.Match -> App.App)
    -> Model
    -> ( Match.Match, HostTable.State, List HostTable.Effect )
    -> ( Model, Cmd Msg )
applyHostWith putApp model ( m, st, effects ) =
    let
        prevPrompt =
            App.match model.app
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
                        if promptAppeared || (over && not (App.isOver model.app)) then
                            animateModal ms

                        else
                            ms
                   )

        h =
            model.host

        next =
            { model
                | app = putApp model.app m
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


mapHostEffects : Model -> List HostTable.Effect -> ( Model, Cmd Msg )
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


guestConfig : Model -> GuestTable.Config
guestConfig model =
    { settings = model.settings
    , menuOpen = model.menuOpen
    , me = Conn.me model.connection
    }


guestState : Model -> GuestTable.State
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


applyGuest : Model -> ( Guest.GuestState, GuestTable.State, List GuestTable.Effect ) -> ( Model, Cmd Msg )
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


isOnlineHost : Model -> Bool
isOnlineHost model =
    model.mode == Online && Conn.role model.connection == Just Host


isOnlineGuest : Model -> Bool
isOnlineGuest model =
    model.mode == Online && Conn.role model.connection == Just Guest


guestEmit : Protocol.Action -> Cmd Msg
guestEmit act =
    Ports.peerCmd (Guest.encodeEmitAct act)


seatIsAuto : Model -> Int -> Bool
seatIsAuto model i =
    if isOnlineHost model then
        model.host.bindings
            |> List.drop i
            |> List.head
            |> Maybe.map .auto
            |> Maybe.withDefault False

    else
        model.settings.auto


setHostSeatAuto : Bool -> Model -> Model
setHostSeatAuto on model =
    let
        h =
            model.host

        me =
            Conn.peers model.connection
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


onlineDisplayName : Model -> String
onlineDisplayName model =
    Conn.trimDisplayName model.settings.oname


beginOnline : Role -> Model -> ( Model, Cmd Msg )
beginOnline role model =
    let
        name =
            onlineDisplayName model

        ( code, seed1 ) =
            case role of
                Host ->
                    randomCode model.seed

                Guest ->
                    ( model.onlineCode, model.seed )
    in
    case Conn.step (StartJoin role code name) Conn.idle of
        Just joining ->
            let
                next =
                    { model
                        | connection = joining
                        , onlineCode = code
                        , onlineStatus = "Mi collego al tavolo…"
                        , seed = seed1
                        , settings =
                            let
                                s =
                                    model.settings
                            in
                            { s | oname = name, mode = "online" }
                        , host =
                            case role of
                                Host ->
                                    Host.init

                                Guest ->
                                    model.host
                        , guest = Guest.init
                        , hostRetries =
                            case role of
                                Host ->
                                    model.hostRetries

                                Guest ->
                                    0
                    }
            in
            ( next
            , Cmd.batch
                [ Ports.peerCmd (Conn.encodeJoin role code name)
                , Ports.settingsSave (Settings.encode next.settings)
                ]
            )

        Nothing ->
            ( { model | onlineStatus = "Non riesco a collegarmi, riprova." }, Cmd.none )


leaveOnline : Model -> ( Model, Cmd Msg )
leaveOnline model =
    let
        afterLeave =
            case Conn.step Leave model.connection of
                Just left ->
                    Conn.step Reset left |> Maybe.withDefault Conn.idle

                Nothing ->
                    Conn.step Reset model.connection |> Maybe.withDefault Conn.idle

        leaveCmd =
            case Conn.role model.connection of
                Just Host ->
                    Cmd.batch
                        [ Ports.peerCmd Host.encodeClosedSt
                        , Task.succeed () |> Task.perform (\_ -> PeerLeaveAfterClosed)
                        ]

                _ ->
                    Ports.peerCmd Conn.encodeLeave
    in
    ( { model
        | connection = afterLeave
        , onlineStatus = ""
        , hostRetries = 0
        , host = Host.init
        , guest = Guest.init
        , app = App.setup
        , paused = False
        , menuOpen = False
        , scheduleId = model.scheduleId + 1
        , remoteHostId = Nothing
        , hostGoneArmed = False
        , hostGoneCheck = model.hostGoneCheck + 1
      }
    , leaveCmd
    )


beginOnlineMatch : Model -> ( Model, Cmd Msg )
beginOnlineMatch model =
    if not (isOnlineHost model && Conn.isLobby model.connection) then
        ( model, Cmd.none )

    else
        let
            peers =
                Conn.peers model.connection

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
            ( { model | onlineStatus = "Servono almeno 2 posti al tavolo." }, Cmd.none )

        else
            case Conn.step MatchStarted model.connection of
                Nothing ->
                    ( model, Cmd.none )

                Just inMatch ->
                    let
                        h =
                            model.host

                        base =
                            { model
                                | connection = inMatch
                                , menuOpen = False
                                , onlineStatus = ""
                                , host =
                                    { h
                                        | bindings = Host.bindingsFromPlans plans
                                        , lastSent = 0
                                    }
                            }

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


rematchOnline : Model -> ( Model, Cmd Msg )
rematchOnline model =
    case ( isOnlineHost model, App.match model.app ) of
        ( True, Just m ) ->
            let
                present =
                    Conn.peers model.connection |> List.map .peer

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


broadcastHost : Model -> ( Model, Cmd Msg )
broadcastHost model =
    case ( isOnlineHost model, App.match model.app ) of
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


markHostSent : Float -> Model -> Model
markHostSent nowMs model =
    let
        h =
            model.host
    in
    { model | host = { h | lastSent = nowMs } }


hostHeartbeat : Float -> Model -> ( Model, Cmd Msg )
hostHeartbeat nowMs model =
    if isOnlineHost model && App.match model.app /= Nothing then
        if model.host.lastSent == 0 || nowMs - model.host.lastSent > 900 then
            broadcastHost model

        else
            ( model, Cmd.none )

    else
        ( model, Cmd.none )


handlePeerMsg : Decode.Value -> Model -> ( Model, Cmd Msg )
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
                            case Conn.step (Joined peerId) model.connection of
                                Just lobby ->
                                    ( { model
                                        | connection = lobby
                                        , onlineStatus = ""
                                        , hostRetries = 0
                                      }
                                    , Task.perform (\p -> PublishPresence (toFloat (Time.posixToMillis p))) Time.now
                                    )

                                Nothing ->
                                    ( model, Cmd.none )

                        PeersChanged list ->
                            case Conn.step (PeersChanged list) model.connection of
                                Just next ->
                                    syncHostWatch { model | connection = next } list

                                Nothing ->
                                    ( model, Cmd.none )

                        Leave ->
                            case
                                Conn.step Leave model.connection
                                    |> Maybe.andThen (Conn.step Reset)
                            of
                                Just idleConn ->
                                    ( { model
                                        | connection = idleConn
                                        , onlineStatus = ""
                                        , host = Host.init
                                        , guest = Guest.init
                                      }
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


handleGuestSt : Decode.Value -> Model -> ( Model, Cmd Msg )
handleGuestSt value model =
    case Decode.decodeValue Guest.decodeStMsg value of
        Err _ ->
            ( model, Cmd.none )

        Ok msg ->
            let
                fromHost =
                    case Conn.hostPeer model.connection of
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
                                if Conn.isLobby model.connection then
                                    Conn.step MatchStarted model.connection |> Maybe.withDefault model.connection

                                else
                                    model.connection

                            base =
                                { model
                                    | connection = conn1
                                    , app = App.syncGuest msg.snap model.app |> Maybe.withDefault model.app
                                    , onlineStatus = ""
                                }

                            ( m2, cmd ) =
                                applyGuest base ( g1, st1, effects )
                        in
                        ( m2, cmd )


guestTableClosed : String -> Model -> ( Model, Cmd Msg )
guestTableClosed status model =
    let
        clearWatch m =
            { m
                | remoteHostId = Nothing
                , hostGoneArmed = False
                , hostGoneCheck = m.hostGoneCheck + 1
            }
    in
    case Conn.step HostDeparted model.connection of
        Just gone ->
            ( clearWatch
                { model
                    | connection = gone
                    , onlineStatus = status
                    , guest = Guest.init
                    , app = App.setup
                    , paused = False
                    , menuOpen = False
                    , scheduleId = model.scheduleId + 1
                    , fxOverlay = Fx.emptyOverlay
                }
            , Cmd.none
            )

        Nothing ->
            case Conn.step SnapshotClosed model.connection of
                Just gone ->
                    ( clearWatch
                        { model
                            | connection = gone
                            , onlineStatus = status
                            , guest = Guest.init
                            , app = App.setup
                            , paused = False
                            , menuOpen = False
                            , scheduleId = model.scheduleId + 1
                            , fxOverlay = Fx.emptyOverlay
                        }
                    , Cmd.none
                    )

                Nothing ->
                    ( clearWatch
                        { model
                            | onlineStatus = status
                            , guest = Guest.init
                            , app = App.setup
                            , menuOpen = False
                        }
                    , Cmd.none
                    )


handlePeersWire : Decode.Value -> Model -> ( Model, Cmd Msg )
handlePeersWire value model =
    case Decode.decodeValue Host.decodePeersDelta value of
        Err _ ->
            case Decode.decodeValue Conn.decodePeerEvent value of
                Ok (PeersChanged list) ->
                    case Conn.step (PeersChanged list) model.connection of
                        Just next ->
                            syncHostWatch { model | connection = next } list

                        Nothing ->
                            ( model, Cmd.none )

                _ ->
                    ( model, Cmd.none )

        Ok delta ->
            case Conn.step (PeersChanged delta.peers) model.connection of
                Nothing ->
                    ( model, Cmd.none )

                Just conn1 ->
                    let
                        base =
                            { model | connection = conn1 }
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
syncHostWatch : Model -> List Conn.PeerInfo -> ( Model, Cmd Msg )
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
        ( { model
            | remoteHostId = hid
            , hostGoneArmed = False
            , hostGoneCheck = model.hostGoneCheck + 1
          }
        , Cmd.none
        )

    else if model.remoteHostId /= Nothing && not model.hostGoneArmed then
        let
            token =
                model.hostGoneCheck + 1
        in
        ( { model | hostGoneArmed = True, hostGoneCheck = token }
        , Process.sleep 5000 |> Task.perform (\_ -> HostGoneCheck token)
        )

    else
        ( model, Cmd.none )


applyHostPresence : List String -> List { peer : String, name : String, sameTab : Bool } -> Model -> ( Model, Cmd Msg )
applyHostPresence left rejoining model =
    case App.match model.app of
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


handleHostAct : String -> Protocol.Action -> Model -> ( Model, Cmd Msg )
handleHostAct peer action model =
    case App.match model.app of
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


handleJoinFailed : String -> Model -> ( Model, Cmd Msg )
handleJoinFailed err model =
    case ( Conn.role model.connection, err ) of
        ( Just Host, "taken" ) ->
            if model.hostRetries < 3 then
                let
                    ( code, seed1 ) =
                        randomCode model.seed

                    name =
                        onlineDisplayName model

                    next =
                        { model
                            | seed = seed1
                            , onlineCode = code
                            , hostRetries = model.hostRetries + 1
                            , onlineStatus = "Mi collego al tavolo…"
                            , connection =
                                Conn.step (StartJoin Host code name) Conn.idle
                                    |> Maybe.withDefault model.connection
                        }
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


resetJoin : Model -> String -> ( Model, Cmd Msg )
resetJoin model status =
    ( { model
        | connection = Conn.idle
        , onlineStatus = status
        , hostRetries = 0
      }
    , Cmd.none
    )


persist : Model -> ( Model, Cmd Msg )
persist model =
    ( model, Ports.settingsSave (Settings.encode model.settings) )


setMode : Mode -> Settings -> Settings
setMode mode s =
    { s
        | mode =
            case mode of
                Local ->
                    "local"

                Online ->
                    "online"
    }


setCount : Int -> Model -> Model
setCount n model =
    { model | settings = Settings.clampRoster n model.settings }


mapPlayer : Int -> (Settings.PlayerSetup -> Settings.PlayerSetup) -> Model -> Model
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


bumpMin : Int -> Model -> Model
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


withFocus : String -> ( Model, Cmd Msg ) -> ( Model, Cmd Msg )
withFocus id ( model, cmd ) =
    ( model, Cmd.batch [ cmd, focusId id ] )


-- SUBSCRIPTIONS


subscriptions : Model -> Sub Msg
subscriptions model =
    Sub.batch
        [ Ports.peerSub PeerMsg
        , Ports.mediaSub (\_ -> MediaIgnored)
        , Ports.settingsLoaded SettingsLoaded
        , if App.isTable model.app || model.paused || (isOnlineGuest model && model.guest.snap /= Nothing) then
            Browser.Events.onAnimationFrameDelta Clock

          else
            Sub.none
        , if isOnlineHost model && App.match model.app /= Nothing then
            Time.every 1000 HostHeartbeat

          else
            Sub.none
        ]



-- VIEW


setupMode : Mode -> Setup.Mode
setupMode mode =
    case mode of
        Local ->
            Setup.Local

        Online ->
            Setup.Online


fromSetupMode : Setup.Mode -> Mode
fromSetupMode mode =
    case mode of
        Setup.Local ->
            Local

        Setup.Online ->
            Online


setupConfig : Setup.Config Msg
setupConfig =
    { setMode = \m -> SetMode (fromSetupMode m)
    , incPlayers = IncPlayers
    , decPlayers = DecPlayers
    , nameInput = NameInput
    , toggleCpu = ToggleCpu
    , setSpeed = SetSpeed
    , setTk = SetTk
    , setAuto = SetAuto
    , setSound = SetSound
    , incMin = IncMin
    , decMin = DecMin
    , startMatch = StartMatch
    , onlineNameInput = OnlineNameInput
    , onlineCodeInput = OnlineCodeInput
    , createTable = CreateTable
    , joinTable = JoinTable
    , leaveTable = LeaveTable
    , incOnlineCpu = IncOnlineCpu
    , decOnlineCpu = DecOnlineCpu
    , startOnlineMatch = StartOnlineMatch
    }


setupState : Model -> Setup.State
setupState model =
    { mode = setupMode model.mode
    , settings = model.settings
    , onlineCode = model.onlineCode
    , onlineStatus = model.onlineStatus
    , connection = model.connection
    , hostCpuFill = model.host.cpuFill
    }


tableRole : Model -> TableView.Role
tableRole model =
    if isOnlineHost model then
        TableView.Host

    else
        TableView.Local


tableChrome : Model -> TableView.Chrome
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
    , mode = setupMode model.mode
    }


tableConfig : Model -> TableView.Config Msg
tableConfig model =
    { humanTap = HumanTap
    , pauseMenu = PauseMenu
    , resume = Resume
    , quitOrLeave =
        if model.mode == Online then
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


guestTableState : Model -> Protocol.Snapshot -> GuestTableView.State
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
        { me = Conn.me model.connection
        , code = Conn.code model.connection
        , peersN = List.length (Conn.peers model.connection)
        , onlineCode = model.onlineCode
        }
    }


overMatchConfig : Model -> Over.MatchConfig Msg
overMatchConfig model =
    { rematch = RematchOnline
    , quitOrLeave =
        if model.mode == Online then
            LeaveTable

        else
            QuitToSetup
    , motionMsg = MotionMsg
    }


overMatchState : Model -> Over.MatchState
overMatchState model =
    { winnerName = model.winnerName
    , match = App.match model.app
    , isHost = isOnlineHost model
    , mode = setupMode model.mode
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


overGuestState : Model -> Over.GuestState
overGuestState model =
    let
        snap =
            case App.snapshot model.app of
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
    if App.isSetup model.app then
        Setup.view setupConfig (setupState model)

    else if App.isTable model.app then
        if isOnlineGuest model then
            case App.snapshot model.app of
                Just snap ->
                    GuestTableView.view guestTableConfig (guestTableState model snap)

                Nothing ->
                    Setup.view setupConfig (setupState model)

        else
            case App.match model.app of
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
