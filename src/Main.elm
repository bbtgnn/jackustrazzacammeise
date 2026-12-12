module Main exposing (Model, Msg(..), Mode(..), init, main, update, view)

import Anim.Engine.Transition as Transition
import Anim.Property.Opacity as Opacity
import Anim.Property.Scale as Scale
import App
import Browser
import Browser.Dom as Dom
import Browser.Events
import Domain
import Domain.Match as Match exposing (Action(..), Answer(..), Phase(..), Prompt(..), RegStage(..))
import Html exposing (Html, Attribute, b, br, button, div, h1, h2, header, input, li, main_, ol, p, section, small, span, text)
import Html.Attributes as Attr
import Html.Events as Events
import Json.Decode as Decode
import Local.Fx as Fx
import Local.Session as Session
import Local.Settings as Settings exposing (Settings, Speed(..))
import Local.Table as Table
import Local.Ui as Ui
import Online.Connection as Conn exposing (Connection, Event(..), Role(..))
import Online.Guest as Guest
import Online.Host as Host
import Online.Protocol as Protocol
import Ports
import Process
import Task
import Time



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

            else if App.isTable model.app && auto then
                case App.match model.app of
                    Just m ->
                        let
                            promptI =
                                Maybe.withDefault -1 (Session.promptSeat m)
                        in
                        if Match.prompt m /= Nothing && not (seatIsCpu m promptI) && seatIsAuto next promptI then
                            let
                                ( m2, cmd ) =
                                    afterMatch next (Match.autoResolve m) True
                            in
                            ( m2, Cmd.batch [ save, guestAct, cmd ] )

                        else if Match.isWaiting m && seatIsAuto next (Match.nextSeat m) then
                            let
                                ( m2, cmd ) =
                                    afterMatch next (Match.apply Step { m | waiting = False }) True
                            in
                            ( m2, Cmd.batch [ save, guestAct, cmd ] )

                        else
                            ( next, Cmd.batch [ save, guestAct ] )

                    Nothing ->
                        ( next, Cmd.batch [ save, guestAct ] )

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
                guestHumanTap model

            else if App.isLocalPlay model.app then
                case App.match model.app of
                    Just m ->
                        applyLocal model
                            (Table.update Table.HumanTap (localConfig model) m (localState model))

                    Nothing ->
                        ( model, Cmd.none )

            else
                case App.match model.app of
                    Just m ->
                        if model.paused || model.menuOpen || Match.isOver m || not (Match.isWaiting m) then
                            ( model, Cmd.none )

                        else
                            afterMatch model (Match.apply Step { m | waiting = False }) True

                    Nothing ->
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

            else
                runSchedule model

        Clock dt ->
            if isOnlineGuest model then
                ( { model | guest = Guest.tickDisplayTl (dt / 1000) model.guest }, Cmd.none )

            else if App.isLocalPlay model.app then
                case App.match model.app of
                    Just m ->
                        applyLocal model
                            (Table.update (Table.Clock dt) (localConfig model) m (localState model))

                    Nothing ->
                        ( model, Cmd.none )

            else
                tickClock dt model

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

            else
                let
                    h =
                        model.host

                    pauseSeat =
                        if isOnlineHost model then
                            Conn.peers model.connection
                                |> List.filter .sameTab
                                |> List.head
                                |> Maybe.andThen
                                    (\p ->
                                        case App.match model.app of
                                            Just m ->
                                                Host.seatForPeer p.peer h.bindings m

                                            Nothing ->
                                                Nothing
                                    )
                                |> Maybe.withDefault 0

                        else
                            0

                    next =
                        { model
                            | paused = True
                            , menuOpen = True
                            , afkLeft = Just (toFloat Match.afkMs)
                            , log = pushLog "Pausa (max 10 secondi)." model.log
                            , motion = animateModal model.motion
                            , host = { h | pauseSeat = pauseSeat }
                        }
                in
                if isOnlineHost next then
                    let
                        ( m2, bcmd ) =
                            broadcastHost next
                    in
                    ( m2, Cmd.batch [ focusId (Ui.dialogSpec "pause-title").focusId, bcmd ] )

                else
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

            else
                resumePlay False model
                    |> withFocus Ui.pauseFocusRestore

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
                applyAnswer (PickFromTarget idx) model

        PlayDrawnCard idx ->
            if isOnlineGuest model then
                ( model, guestEmit (Protocol.Reg idx) )

            else if App.isLocalPlay model.app then
                localAnswer (PlayDrawn idx) model

            else
                applyAnswer (PlayDrawn idx) model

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
                            applyAnswer (SwapSeats a j) { model | swapSel = Nothing }

        SwapFinish ->
            if isOnlineGuest model then
                ( { model | swapSel = Nothing }, guestEmit Protocol.Done )

            else if App.isLocalPlay model.app then
                localAnswer Done { model | swapSel = Nothing }

            else
                applyAnswer Done { model | swapSel = Nothing }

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


runSchedule : Model -> ( Model, Cmd Msg )
runSchedule model =
    case App.match model.app of
        Nothing ->
            ( model, Cmd.none )

        Just m ->
            if not (Session.canSchedule model.paused (Match.isOver m)) || model.menuOpen then
                ( model, Cmd.none )

            else if Match.prompt m /= Nothing then
                let
                    seat =
                        Maybe.withDefault -1 (Session.promptSeat m)
                in
                if seatIsCpu m seat || seatIsAuto model seat then
                    afterMatch model (Match.autoStep m) True

                else
                    ( { model | afkLeft = Just (toFloat Match.afkMs) }
                    , focusId (promptDialog (Match.prompt m)).focusId
                    )

            else if Session.needsHumanTap (seatIsAuto model (Match.nextSeat m)) m then
                let
                    m1 =
                        Match.beginWait m

                    h =
                        model.host

                    next =
                        { model
                            | app = App.putMatch m1 model.app
                            , afkLeft = Just (toFloat Match.afkMs)
                            , host = { h | waitSeq = h.seq + 1 }
                        }
                in
                broadcastHost next

            else
                afterMatch model (Match.apply Step m) True


afterMatch : Model -> Match.Match -> Bool -> ( Model, Cmd Msg )
afterMatch model m reschedule =
    let
        over =
            Match.isOver m

        winnerName =
            Match.winner m
                |> Maybe.map (Session.seatName m)

        sid =
            model.scheduleId + 1

        events =
            case App.match model.app of
                Just prev ->
                    Fx.diff prev m

                Nothing ->
                    []

        gated =
            Fx.gateSound model.settings.sound events

        hold =
            Fx.scheduleHold model.settings.tk events

        delay =
            Session.delayMs model.settings.speed (Match.phase m) + hold

        overlay =
            Fx.overlayFrom events

        gen =
            if hasOverlayVisual overlay then
                model.fxGen + 1

            else
                model.fxGen

        clearMs =
            overlayClearMs model.settings.tk overlay

        hadPrompt =
            case App.match model.app of
                Just prev ->
                    Match.prompt prev /= Nothing

                Nothing ->
                    False

        promptGone =
            hadPrompt && Match.prompt m == Nothing

        promptAppeared =
            case App.match model.app of
                Just prev ->
                    Match.prompt prev == Nothing && Match.prompt m /= Nothing

                Nothing ->
                    Match.prompt m /= Nothing

        motion =
            model.motion
                |> (\st ->
                        if overlay.toast /= Nothing then
                            animateToast st

                        else
                            st
                   )
                |> (\st ->
                        if overlay.shout /= Nothing then
                            animateShout st

                        else
                            st
                   )
                |> (\st ->
                        if promptAppeared || over then
                            animateModal st

                        else
                            st
                   )

        schedCmd =
            if over || not reschedule || model.paused then
                Cmd.none

            else
                schedule sid delay

        focusCmd =
            if promptGone && not over then
                focusId Ui.promptFocusRestore

            else
                Cmd.none

        mediaCmd =
            gated
                |> Fx.mediaCmds
                |> List.map Ports.mediaCmd
                |> Cmd.batch

        clearCmd =
            if hasOverlayVisual overlay then
                Process.sleep (toFloat clearMs)
                    |> Task.perform (\_ -> FxClear gen)

            else
                Cmd.none

        nextOverlay =
            mergeFxOverlay overlay model.fxOverlay

        h0 =
            model.host

        nextModel =
            { model
                | app = App.syncMatch m model.app |> Maybe.withDefault (App.putMatch m model.app)
                , winnerName = winnerName
                , scheduleId = sid
                , afkLeft = Nothing
                , swapSel =
                    if Match.prompt m == Nothing then
                        Nothing

                    else
                        model.swapSel
                , fxOverlay = nextOverlay
                , fxGen = gen
                , slapId = Fx.slapCardId (App.match model.app) m
                , motion = motion
                , host =
                    if isOnlineHost model then
                        { h0 | fxq = h0.fxq ++ Host.fxFromLocal gated }

                    else
                        h0
            }

        ( broadcastModel, broadcastCmd ) =
            if isOnlineHost nextModel then
                broadcastHost nextModel

            else
                ( nextModel, Cmd.none )
    in
    ( broadcastModel
    , Cmd.batch [ schedCmd, focusCmd, mediaCmd, clearCmd, broadcastCmd ]
    )


applyAnswer : Answer -> Model -> ( Model, Cmd Msg )
applyAnswer ans model =
    case App.match model.app of
        Just m ->
            if model.paused || Match.isOver m then
                ( model, Cmd.none )

            else
                afterMatch model (Match.apply (Answer ans) m) True

        Nothing ->
            ( model, Cmd.none )


resumePlay : Bool -> Model -> ( Model, Cmd Msg )
resumePlay auto model =
    case App.match model.app of
        Nothing ->
            ( model, Cmd.none )

        Just m ->
            if not model.paused then
                ( { model | menuOpen = False }, Cmd.none )

            else
                let
                    h =
                        model.host

                    base =
                        { model
                            | paused = False
                            , menuOpen = False
                            , afkLeft = Nothing
                            , host = { h | pauseSeat = -1 }
                        }

                    sid =
                        model.scheduleId + 1
                in
                if auto then
                    if Match.isWaiting m then
                        afterMatch
                            { base | log = pushLog "Pausa finita: si riparte." model.log, scheduleId = sid }
                            (Match.apply Step { m | waiting = False })
                            True

                    else if Match.prompt m /= Nothing then
                        afterMatch
                            { base | log = pushLog "Pausa finita: si riparte." model.log, scheduleId = sid }
                            (Match.autoStep m)
                            True

                    else
                        let
                            next =
                                { base | scheduleId = sid, log = pushLog "Pausa finita: si riparte." model.log }
                        in
                        if isOnlineHost next then
                            let
                                ( m2, bcmd ) =
                                    broadcastHost next
                            in
                            ( m2, Cmd.batch [ schedule sid 300, bcmd ] )

                        else
                            ( next, schedule sid 300 )

                else
                    let
                        next =
                            { base | scheduleId = sid }
                    in
                    if isOnlineHost next then
                        let
                            ( m2, bcmd ) =
                                broadcastHost next
                        in
                        ( m2, Cmd.batch [ schedule sid 300, bcmd ] )

                    else
                        ( next, schedule sid 300 )


tickClock : Float -> Model -> ( Model, Cmd Msg )
tickClock dtMs model =
    case App.match model.app of
        Nothing ->
            ( model, Cmd.none )

        Just m ->
            if Match.isOver m then
                ( model, Cmd.none )

            else if model.paused then
                case model.afkLeft of
                    Just left ->
                        let
                            left1 =
                                left - dtMs
                        in
                        if left1 <= 0 then
                            resumePlay True model

                        else
                            ( { model | afkLeft = Just left1 }, Cmd.none )

                    Nothing ->
                        ( model, Cmd.none )

            else
                let
                    -- AFK on wait / human prompt
                    afkCmd =
                        case model.afkLeft of
                            Just left ->
                                let
                                    left1 =
                                        left - dtMs
                                in
                                if left1 <= 0 then
                                    if Match.isWaiting m then
                                        Just
                                            (afterMatch
                                                { model
                                                    | log =
                                                        pushLog
                                                            (Session.afkWaitLog (Session.seatName m (Match.nextSeat m)))
                                                            model.log
                                                }
                                                (Match.apply ExpireAfk m)
                                                True
                                            )

                                    else if Match.prompt m /= Nothing then
                                        let
                                            nm =
                                                Session.promptSeat m
                                                    |> Maybe.map (Session.seatName m)
                                                    |> Maybe.withDefault "Qualcuno"
                                        in
                                        Just
                                            (afterMatch
                                                { model | log = pushLog (Session.afkPromptLog nm) model.log }
                                                (Match.apply ExpireAfk m)
                                                True
                                            )

                                    else
                                        Just ( { model | afkLeft = Nothing }, Cmd.none )

                                else
                                    Just ( { model | afkLeft = Just left1 }, Cmd.none )

                            Nothing ->
                                Nothing
                in
                case afkCmd of
                    Just result ->
                        result

                    Nothing ->
                        if Match.timerExpired m || Match.phase m /= Play || model.menuOpen then
                            ( model, Cmd.none )

                        else
                            let
                                t1 =
                                    model.tLeft - dtMs / 1000
                            in
                            if t1 <= 0 then
                                afterMatch
                                    { model | tLeft = 0, log = pushLog "Tempo scaduto!" model.log }
                                    (Match.apply ExpireTimer m)
                                    True

                            else
                                ( { model | tLeft = t1 }, Cmd.none )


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


guestHumanTap : Model -> ( Model, Cmd Msg )
guestHumanTap model =
    case ( model.guest.snap, Conn.me model.connection ) of
        ( Just snap, Just meId ) ->
            if model.menuOpen || snap.ov || snap.pa || snap.w < 0 || not (Guest.mine meId snap.w snap) then
                ( model, Cmd.none )

            else
                ( model, guestEmit (Protocol.Tap snap.s) )

        _ ->
            ( model, Cmd.none )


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
    let
        n =
            String.trim model.settings.oname
    in
    if n == "" then
        "Giocatore"

    else
        String.left 12 n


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
      }
    , Ports.peerCmd Conn.encodeLeave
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
                        seed1 =
                            modBy 2147483647 (model.seed * 1103515245 + 12345)

                        deck =
                            Session.shuffleDeck seed1 Match.buildDeck

                        dealer =
                            modBy n seed1

                        m0 =
                            Session.startMatch
                                { names = List.map .name plans
                                , cpus = List.map .cpu plans
                                , dealer = dealer
                                , deck = deck
                                , minSeconds = model.settings.min
                                }

                        h =
                            model.host

                        episode =
                            "e" ++ String.fromInt seed1

                        host1 =
                            { h
                                | bindings = Host.bindingsFromPlans plans
                                , episode = episode
                                , seq = 0
                                , waitSeq = 0
                                , pauseSeat = -1
                                , lastSent = 0
                                , fxq = []
                            }

                        dealerName =
                            Session.seatName m0 dealer

                        nextName =
                            Session.seatName m0 (Match.nextSeat m0)

                        centerN =
                            List.length (Match.center m0)

                        logs =
                            ([ "Mazziere: " ++ dealerName ++ ". Comincia " ++ nextName ++ "." ]
                                ++ (if centerN > 0 then
                                        [ String.fromInt centerN ++ " carte avanzate vanno al centro." ]

                                    else
                                        []
                                   )
                            )
                                |> List.reverse

                        sid =
                            model.scheduleId + 1

                        next =
                            { model
                                | connection = inMatch
                                , app = App.enterHost m0 model.app |> Maybe.withDefault model.app
                                , log = logs
                                , paused = False
                                , menuOpen = False
                                , tLeft = toFloat (Match.timerSet m0)
                                , scheduleId = sid
                                , afkLeft = Nothing
                                , swapSel = Nothing
                                , winnerName = Nothing
                                , seed = seed1
                                , fxOverlay = Fx.emptyOverlay
                                , slapId = Nothing
                                , host = host1
                                , onlineStatus = ""
                            }
                    in
                    broadcastHost next
                        |> (\( m2, bcmd ) -> ( m2, Cmd.batch [ schedule sid 900, bcmd ] ))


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

                n =
                    List.length plans

                seed1 =
                    modBy 2147483647 (model.seed * 1103515245 + 12345)

                deck =
                    Session.shuffleDeck seed1 Match.buildDeck

                dealer =
                    modBy (max 1 n) seed1

                m0 =
                    Session.startMatch
                        { names = List.map .name plans
                        , cpus = List.map .cpu plans
                        , dealer = dealer
                        , deck = deck
                        , minSeconds = model.settings.min
                        }

                h =
                    model.host

                host1 =
                    { h
                        | bindings = Host.bindingsFromPlans plans
                        , episode = "e" ++ String.fromInt seed1
                        , seq = 0
                        , waitSeq = 0
                        , pauseSeat = -1
                        , lastSent = 0
                        , fxq = []
                    }

                sid =
                    model.scheduleId + 1

                next =
                    { model
                        | app = App.rematchHost m0 model.app |> Maybe.withDefault model.app
                        , log =
                            [ "Mazziere: "
                                ++ Session.seatName m0 dealer
                                ++ ". Comincia "
                                ++ Session.seatName m0 (Match.nextSeat m0)
                                ++ "."
                            ]
                        , paused = False
                        , menuOpen = False
                        , tLeft = toFloat (Match.timerSet m0)
                        , scheduleId = sid
                        , afkLeft = Nothing
                        , swapSel = Nothing
                        , winnerName = Nothing
                        , seed = seed1
                        , fxOverlay = Fx.emptyOverlay
                        , slapId = Nothing
                        , host = host1
                    }
            in
            broadcastHost next
                |> (\( m2, bcmd ) -> ( m2, Cmd.batch [ schedule sid 900, bcmd ] ))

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
                                    , Cmd.none
                                    )

                                Nothing ->
                                    ( model, Cmd.none )

                        PeersChanged list ->
                            case Conn.step (PeersChanged list) model.connection of
                                Just next ->
                                    ( { model | connection = next }, Cmd.none )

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
                case Guest.applySt msg.snap model.guest of
                    Guest.Closed ->
                        guestTableClosed "Tavolo chiuso." model

                    Guest.Ignored ->
                        ( model, Cmd.none )

                    Guest.Invalid ->
                        ( model, Cmd.none )

                    Guest.Accepted g1 ->
                        applyGuestAccepted g1 msg.snap model


guestTableClosed : String -> Model -> ( Model, Cmd Msg )
guestTableClosed status model =
    case Conn.step HostDeparted model.connection of
        Just gone ->
            ( { model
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
                    ( { model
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
                    ( { model
                        | onlineStatus = status
                        , guest = Guest.init
                        , app = App.setup
                        , menuOpen = False
                      }
                    , Cmd.none
                    )


applyGuestAccepted : Guest.GuestState -> Protocol.Snapshot -> Model -> ( Model, Cmd Msg )
applyGuestAccepted g1 snap model =
    let
        conn1 =
            if Conn.isLobby model.connection then
                Conn.step MatchStarted model.connection |> Maybe.withDefault model.connection

            else
                model.connection

        over =
            snap.ov || snap.go /= Nothing

        localFx =
            fxFromProtocol snap.fx

        gated =
            Fx.gateSound model.settings.sound localFx

        overlay =
            Fx.overlayFrom localFx

        gen =
            if hasOverlayVisual overlay then
                model.fxGen + 1

            else
                model.fxGen

        clearMs =
            overlayClearMs model.settings.tk overlay

        motion =
            model.motion
                |> (\st ->
                        if overlay.toast /= Nothing then
                            animateToast st

                        else
                            st
                   )
                |> (\st ->
                        if overlay.shout /= Nothing then
                            animateShout st

                        else
                            st
                   )
                |> (\st ->
                        if snap.pr /= Nothing || over then
                            animateModal st

                        else
                            st
                   )

        nextOverlay =
            mergeFxOverlay overlay model.fxOverlay

        mediaCmd =
            gated
                |> Fx.mediaCmds
                |> List.map Ports.mediaCmd
                |> Cmd.batch

        clearCmd =
            if hasOverlayVisual overlay then
                Process.sleep (toFloat clearMs)
                    |> Task.perform (\_ -> FxClear gen)

            else
                Cmd.none

        winnerName =
            case snap.go of
                Just go ->
                    Just go.w

                Nothing ->
                    model.winnerName

        slapId =
            snap.top
                |> List.reverse
                |> List.head
                |> Maybe.map .id
    in
    ( { model
        | connection = conn1
        , guest = g1
        , app = App.syncGuest snap model.app |> Maybe.withDefault model.app
        , menuOpen =
            if snap.pa then
                False

            else
                model.menuOpen
        , paused = snap.pa
        , swapSel =
            if snap.pr == Nothing then
                Nothing

            else
                model.swapSel
        , winnerName = winnerName
        , log = snap.lg
        , tLeft = g1.displayTl
        , fxOverlay = nextOverlay
        , fxGen = gen
        , slapId = slapId
        , motion = motion
        , onlineStatus = ""
      }
    , Cmd.batch [ mediaCmd, clearCmd ]
    )


fxFromProtocol : List Protocol.FxEvent -> List Fx.Fx
fxFromProtocol =
    List.filterMap
        (\fx ->
            case fx of
                Protocol.Sfx k ->
                    Just (Fx.Sfx k)

                Protocol.Buzz ms ->
                    Just (Fx.Buzz (Fx.BuzzMs ms))

                Protocol.Toast b s ->
                    Just (Fx.Toast { big = b, sub = s })

                Protocol.Shout w ->
                    Just (Fx.Shout w)

                Protocol.Take o n big ->
                    Just (Fx.Take { owner = o, n = n, big = big })

                Protocol.UnknownFx _ ->
                    Nothing
        )


handlePeersWire : Decode.Value -> Model -> ( Model, Cmd Msg )
handlePeersWire value model =
    case Decode.decodeValue Host.decodePeersDelta value of
        Err _ ->
            case Decode.decodeValue Conn.decodePeerEvent value of
                Ok (PeersChanged list) ->
                    case Conn.step (PeersChanged list) model.connection of
                        Just next ->
                            ( { model | connection = next }, Cmd.none )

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
                        in
                        ( { base | host = { h | cpuFill = cpu } }, Cmd.none )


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
                        , app = App.putMatch m4 model.app
                        , log = logs2
                    }
            in
            if afterLeft.needClear && not model.paused then
                afterMatch next m4 True

            else if b2 /= model.host.bindings || m4 /= m0 then
                afterMatch next m4 (afterLeft.needResolve || afterLeft.needClear)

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
                                afterMatch model (Match.apply Step { m | waiting = False }) True

                        Host.DoAnswer ans ->
                            applyAnswer ans model

                        Host.DoPause ->
                            if model.paused || Match.isOver m || model.menuOpen then
                                ( model, Cmd.none )

                            else
                                let
                                    h =
                                        model.host

                                    next =
                                        { model
                                            | paused = True
                                            , menuOpen = True
                                            , afkLeft = Just (toFloat Match.afkMs)
                                            , log = pushLog "Pausa (max 10 secondi)." model.log
                                            , host = { h | pauseSeat = seat }
                                            , motion = animateModal model.motion
                                        }
                                in
                                broadcastHost next

                        Host.DoResume ->
                            if model.paused && model.host.pauseSeat == seat then
                                resumePlay False model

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
                            in
                            if on then
                                if Match.prompt m /= Nothing && Session.promptSeat m == Just seat then
                                    afterMatch
                                        { next | log = pushLog (nm ++ ": autoplay attivo.") model.log }
                                        (Match.autoResolve m)
                                        True

                                else if Match.isWaiting m && Match.nextSeat m == seat then
                                    afterMatch
                                        { next | log = pushLog (nm ++ ": autoplay attivo.") model.log }
                                        (Match.apply Step { m | waiting = False })
                                        True

                                else
                                    broadcastHost { next | log = pushLog (nm ++ ": autoplay attivo.") model.log }

                            else
                                broadcastHost { next | log = pushLog (nm ++ ": autoplay spento.") model.log }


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


viewOnlinePanel : Model -> Html Msg
viewOnlinePanel model =
    let
        inLobby =
            Conn.isLobby model.connection || Conn.isJoining model.connection

        lobbyPeers =
            Conn.peers model.connection
                |> List.filter (\p -> String.trim p.name /= "")
                |> List.sortBy
                    (\p ->
                        ( if p.role == Just "host" then
                            0

                          else
                            1
                        , p.t
                        )
                    )

        codeLabel =
            Maybe.withDefault model.onlineCode (Conn.code model.connection)
                |> String.toUpper

        isHost =
            Conn.role model.connection == Just Host
    in
    if Conn.isHostGone model.connection then
        div [ Attr.class "opt", Attr.id "onlinep" ]
            [ h2 [] [ text "Tavolo chiuso" ]
            , p [ Attr.class "warn" ] [ text model.onlineStatus ]
            , button [ Attr.type_ "button", Attr.class "ghost", Events.onClick LeaveTable ] [ text "Torna al setup" ]
            ]

    else if inLobby then
        div [ Attr.class "opt", Attr.id "lobby" ]
            [ h2 []
                [ text "Tavolo "
                , span [ Attr.class "code" ] [ text codeLabel ]
                ]
            , p [ Attr.class "note", Attr.id "lnote" ]
                [ text
                    (if isHost then
                        "Dai questo codice agli amici: lo scrivono in \"Gioca online\" e toccano Entra."

                     else
                        "Sei al tavolo. Aspetta che il banco inizi la partita."
                    )
                ]
            , Html.ul [ Attr.id "lpl", Attr.class "lpl" ]
                (if List.isEmpty lobbyPeers then
                    [ li [] [ text "Collegamento…" ] ]

                 else
                    List.map lobbyPeerRow lobbyPeers
                )
            , p [ Attr.class "warn", Attr.id "lwait" ]
                [ text
                    (if Conn.isJoining model.connection then
                        model.onlineStatus

                     else
                        ""
                    )
                ]
            , if isHost && Conn.isLobby model.connection then
                div [ Attr.id "lhost", Attr.class "opt" ]
                    [ div [ Attr.class "stp" ]
                        [ button
                            [ Attr.type_ "button"
                            , Attr.id "cm"
                            , Attr.attribute "aria-label" "Meno CPU"
                            , Events.onClick DecOnlineCpu
                            ]
                            [ text "−" ]
                        , Html.node "output" [ Attr.id "cn" ] [ text (String.fromInt model.host.cpuFill) ]
                        , button
                            [ Attr.type_ "button"
                            , Attr.id "cp"
                            , Attr.attribute "aria-label" "Più CPU"
                            , Events.onClick IncOnlineCpu
                            ]
                            [ text "+" ]
                        ]
                    , p [ Attr.class "note" ] [ text "CPU di riempimento al tavolo." ]
                    , button
                        [ Attr.type_ "button"
                        , Attr.id "lstart"
                        , Attr.class "big"
                        , Attr.disabled (List.length lobbyPeers + model.host.cpuFill < 2)
                        , Events.onClick StartOnlineMatch
                        ]
                        [ text "Si gioca!" ]
                    ]

              else
                text ""
            , button [ Attr.type_ "button", Attr.id "lleave", Attr.class "ghost", Events.onClick LeaveTable ] [ text "Esci dal tavolo" ]
            ]

    else
        div [ Attr.class "opt", Attr.id "onlinep" ]
            [ h2 [] [ text "Gioca online" ]
            , p [ Attr.class "note" ]
                [ text "Ognuno gioca dal suo telefono. Chi crea il tavolo fa da banco: tiene la partita e deve restare con la pagina aperta fino alla fine." ]
            , Html.label [ Attr.class "opt" ]
                [ span [] [ text "Il tuo nome" ]
                , input
                    [ Attr.id "oname"
                    , Attr.class "tx"
                    , Attr.type_ "text"
                    , Attr.maxlength 12
                    , Attr.attribute "autocomplete" "nickname"
                    , Attr.value model.settings.oname
                    , Events.onInput OnlineNameInput
                    ]
                    []
                ]
            , button
                [ Attr.type_ "button"
                , Attr.id "create"
                , Attr.class "big"
                , Events.onClick CreateTable
                ]
                [ text "Crea un tavolo" ]
            , span [ Attr.class "note" ] [ text "Oppure entra al tavolo di un amico:" ]
            , div [ Attr.class "join" ]
                [ input
                    [ Attr.id "ocode"
                    , Attr.class "tx"
                    , Attr.type_ "text"
                    , Attr.maxlength 4
                    , Attr.placeholder "CODICE"
                    , Attr.attribute "aria-label" "Codice del tavolo"
                    , Attr.attribute "autocapitalize" "characters"
                    , Attr.attribute "autocomplete" "off"
                    , Attr.value model.onlineCode
                    , Events.onInput OnlineCodeInput
                    ]
                    []
                , button
                    [ Attr.type_ "button"
                    , Attr.id "join"
                    , Attr.class "big alt"
                    , Events.onClick JoinTable
                    ]
                    [ text "Entra" ]
                ]
            , p [ Attr.class "warn", Attr.id "ostat" ] [ text model.onlineStatus ]
            ]


lobbyPeerRow : Conn.PeerInfo -> Html Msg
lobbyPeerRow p =
    li []
        [ text (String.left 12 p.name)
        , if p.role == Just "host" then
            Html.em [] [ text " banco" ]

          else
            text ""
        , if p.sameTab then
            Html.em [ Attr.class "y" ] [ text " tu" ]

          else
            text ""
        ]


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


seatIsCpu : Match.Match -> Int -> Bool
seatIsCpu m i =
    Match.seats m
        |> List.drop i
        |> List.head
        |> Maybe.map .cpu
        |> Maybe.withDefault True


pushLog : String -> List String -> List String
pushLog line log =
    List.take 30 (line :: log)


focusId : String -> Cmd Msg
focusId id =
    Task.attempt (\_ -> FocusNoOp) (Dom.focus id)


withFocus : String -> ( Model, Cmd Msg ) -> ( Model, Cmd Msg )
withFocus id ( model, cmd ) =
    ( model, Cmd.batch [ cmd, focusId id ] )


promptDialog : Maybe Prompt -> Ui.DialogSpec
promptDialog prompt =
    case prompt of
        Just (Swap _) ->
            Ui.dialogSpec "prompt-swap-title"

        _ ->
            Ui.dialogSpec "prompt-rg-title"


dialogAttrs : Model -> Ui.DialogSpec -> List (Attribute Msg)
dialogAttrs model d =
    [ Attr.class "modal"
    , Attr.attribute "role" d.role
    , Attr.attribute "aria-modal" d.ariaModal
    , Attr.attribute "aria-labelledby" d.ariaLabelledby
    ]
        ++ Transition.attributes "modal" model.motion
        ++ Transition.events MotionMsg


dialogTitle : Ui.DialogSpec -> String -> Html Msg
dialogTitle d label =
    h2 [ Attr.id d.ariaLabelledby, Attr.tabindex -1 ] [ text label ]


afkCountdownBar : Maybe Float -> Html Msg
afkCountdownBar afkLeft =
    case afkLeft of
        Nothing ->
            text ""

        Just left ->
            let
                f =
                    Session.afkFraction left (toFloat Match.afkMs)
            in
            b
                [ Attr.class "tb"
                , Attr.attribute "aria-hidden" "true"
                , Attr.style "transform" ("scaleX(" ++ String.fromFloat f ++ ")")
                ]
                []


afkModalBar : Maybe Float -> Html Msg
afkModalBar afkLeft =
    case afkLeft of
        Nothing ->
            text ""

        Just _ ->
            div [ Attr.class "mtb" ] [ afkCountdownBar afkLeft ]


afkSeatIndex : Model -> Match.Match -> Maybe Int
afkSeatIndex model m =
    case model.afkLeft of
        Nothing ->
            Nothing

        Just _ ->
            if model.paused then
                Nothing

            else if Match.isWaiting m then
                Just (Match.nextSeat m)

            else
                Session.promptSeat m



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


view : Model -> Html Msg
view model =
    if App.isSetup model.app then
        viewSetup model

    else if App.isTable model.app then
        if isOnlineGuest model then
            case App.snapshot model.app of
                Just snap ->
                    viewGuestTable model snap

                Nothing ->
                    viewSetup model

        else
            viewTable model

    else if isOnlineGuest model then
        viewGuestOver model

    else
        viewOver model


viewSetup : Model -> Html Msg
viewSetup model =
    let
        s =
            model.settings

        n =
            List.length s.players

        band =
            defaultMin n

        mins =
            Maybe.withDefault band s.min
    in
    main_ [ Attr.id "setup", Attr.class "shell", Attr.attribute "aria-label" Domain.brand ]
        [ section [ Attr.class "hero" ]
            [ div [ Attr.class "fan", Attr.attribute "aria-hidden" "true" ]
                [ div [ Attr.class "card jk" ] [ text "JOLLY" ]
                , div [ Attr.class "card red" ] [ text "J♦" ]
                , div [ Attr.class "card rg" ] [ text "§" ]
                ]
            , h1 []
                [ text "Jack U'Strazze"
                , br [] []
                , text "Cammeise"
                ]
            , p [ Attr.class "lead" ]
                [ text "Da 2 a 10 giocatori, due mazzi da Scala 40 con i jolly e le carte regolamento. Giochi contro la CPU, passandovi il telefono oppure online, ognuno dal suo." ]
            ]
        , section [ Attr.class "panel" ]
            [ div [ Attr.class "seg mode", Attr.id "mode" ]
                [ modeButton Local "Su questo telefono" (model.mode == Local)
                , modeButton Online "Gioca online" (model.mode == Online)
                ]
            , case model.mode of
                Local ->
                    div [ Attr.class "opt", Attr.id "localp" ]
                        [ h2 [] [ text "Giocatori" ]
                        , div [ Attr.class "stp" ]
                            [ button [ Attr.type_ "button", Attr.attribute "aria-label" "Meno giocatori", Events.onClick DecPlayers ] [ text "−" ]
                            , Html.node "output" [ Attr.id "np" ] [ text (String.fromInt n) ]
                            , button [ Attr.type_ "button", Attr.attribute "aria-label" "Più giocatori", Events.onClick IncPlayers ] [ text "+" ]
                            ]
                        , div [ Attr.id "plist", Attr.class "opt" ]
                            (List.indexedMap playerRow s.players)
                        , p [ Attr.class "note" ]
                            [ text "Tocca CPU o Umano per decidere chi gioca davvero. Con più umani vi passate il telefono." ]
                        ]

                Online ->
                    viewOnlinePanel model
            , div [ Attr.id "timerp", Attr.class "opt" ]
                [ h2 [] [ text "Timer" ]
                , div [ Attr.class "stp" ]
                    [ button [ Attr.type_ "button", Attr.attribute "aria-label" "Meno minuti", Events.onClick DecMin ] [ text "−" ]
                    , Html.node "output" [ Attr.id "tmin" ] [ text (String.fromInt mins ++ " min") ]
                    , button [ Attr.type_ "button", Attr.attribute "aria-label" "Più minuti", Events.onClick IncMin ] [ text "+" ]
                    ]
                , p [ Attr.class "note", Attr.id "tnote" ]
                    [ text ("Da regolamento con " ++ String.fromInt n ++ " giocatori: " ++ String.fromInt band ++ " minuti.") ]
                ]
            , h2 [] [ text "Opzioni" ]
            , speedSeg "Velocità della CPU" s.speed SetSpeed
            , speedSeg "Velocità delle prese" s.tk SetTk
            , div [ Attr.class "opt", Attr.id "autop" ]
                [ span [] [ text "Il tuo scarto" ]
                , div [ Attr.class "seg" ]
                    [ segBool False "Tocchi tu" (not s.auto) (SetAuto False)
                    , segBool True "Automatico" s.auto (SetAuto True)
                    ]
                ]
            , div [ Attr.class "opt" ]
                [ span [] [ text "Suoni" ]
                , div [ Attr.class "seg" ]
                    [ segBool True "Sì" s.sound (SetSound True)
                    , segBool False "No" (not s.sound) (SetSound False)
                    ]
                ]
            , if model.mode == Local then
                button [ Attr.type_ "button", Attr.id "go", Attr.class "big", Events.onClick StartMatch ] [ text "Si gioca!" ]

              else
                text ""
            ]
        ]


playerRow : Int -> Settings.PlayerSetup -> Html Msg
playerRow i p =
    div [ Attr.class "prow" ]
        [ input
            [ Attr.class "tx"
            , Attr.type_ "text"
            , Attr.value p.name
            , Attr.maxlength 12
            , Attr.attribute "aria-label" ("Nome giocatore " ++ String.fromInt (i + 1))
            , Events.onInput (NameInput i)
            ]
            []
        , button
            [ Attr.type_ "button"
            , Attr.classList [ ( "tog", True ), ( "on", not p.cpu ) ]
            , Events.onClick (ToggleCpu i)
            ]
            [ text
                (if p.cpu then
                    "CPU"

                 else
                    "Umano"
                )
            ]
        ]


modeButton : Mode -> String -> Bool -> Html Msg
modeButton mode label pressed =
    button
        [ Attr.type_ "button"
        , Attr.attribute "aria-pressed"
            (if pressed then
                "true"

             else
                "false"
            )
        , Events.onClick (SetMode mode)
        ]
        [ text label ]


speedSeg : String -> Speed -> (Speed -> Msg) -> Html Msg
speedSeg title current toMsg =
    div [ Attr.class "opt" ]
        [ span [] [ text title ]
        , div [ Attr.class "seg" ]
            [ segSpeed Slow "Lenta" current toMsg
            , segSpeed Norm "Normale" current toMsg
            , segSpeed Fast "Veloce" current toMsg
            ]
        ]


segSpeed : Speed -> String -> Speed -> (Speed -> Msg) -> Html Msg
segSpeed v label current toMsg =
    button
        [ Attr.type_ "button"
        , Attr.attribute "aria-pressed"
            (if v == current then
                "true"

             else
                "false"
            )
        , Events.onClick (toMsg v)
        ]
        [ text label ]


segBool : Bool -> String -> Bool -> Msg -> Html Msg
segBool _ label pressed msg =
    button
        [ Attr.type_ "button"
        , Attr.attribute "aria-pressed"
            (if pressed then
                "true"

             else
                "false"
            )
        , Events.onClick msg
        ]
        [ text label ]


viewGuestTable : Model -> Protocol.Snapshot -> Html Msg
viewGuestTable model snap =
    let
        meId =
            Maybe.withDefault "" (Conn.me model.connection)

        n =
            List.length snap.pl

        me =
            Guest.mySeat meId snap |> Maybe.withDefault 0

        myWait =
            snap.w >= 0 && Guest.mine meId snap.w snap

        displayTl =
            model.guest.displayTl

        codeLabel =
            Maybe.withDefault model.onlineCode (Conn.code model.connection)
                |> String.toUpper

        peersN =
            List.length (Conn.peers model.connection)
    in
    main_ [ Attr.id "game", Attr.class "shell game" ]
        [ header [ Attr.class "top" ]
            [ div [ Attr.class "tbox" ]
                [ span
                    [ Attr.id "tm"
                    , Attr.classList [ ( "low", displayTl <= 30 && not snap.ov ) ]
                    ]
                    [ text
                        (if snap.ph == "timer" || snap.te then
                            "0:00"

                         else
                            Session.formatTimer (floor displayTl)
                        )
                    ]
                , small [ Attr.id "tx" ]
                    [ text (String.fromInt snap.x ++ " da scartare") ]
                ]
            , button [ Attr.type_ "button", Attr.id "pause", Attr.class "ic", Attr.attribute "aria-label" "Pausa e menu", Events.onClick PauseMenu ] [ text "II" ]
            ]
        , div [ Attr.id "felt", Attr.class "felt" ]
            (List.indexedMap (guestSeatChip model n me meId snap) snap.pl
                ++ [ div [ Attr.class "mid" ]
                        [ div [ Attr.id "pile", Attr.class "pile" ]
                            (if List.isEmpty snap.top then
                                [ div [ Attr.class "empty" ] [ text "mazzo\nvuoto" ] ]

                             else
                                List.indexedMap (\i c -> viewCardArr model.slapId c i) snap.top
                            )
                        , div [ Attr.id "cnt", Attr.class "cnt" ]
                            [ text
                                (String.fromInt snap.cn
                                    ++ (if snap.cn == 1 then
                                            " carta al centro"

                                        else
                                            " carte al centro"
                                       )
                                    ++ (if snap.bu > 0 then
                                            " · " ++ String.fromInt snap.bu ++ " bruciate"

                                        else
                                            ""
                                       )
                                )
                            ]
                        ]
                   ]
                ++ takeFlyNodes model n me
            )
        , div
            [ Attr.id "claim"
            , Attr.classList [ ( "claim", True ), ( "hot", snap.hot ) ]
            ]
            [ text snap.cl ]
        , ol [ Attr.id "log", Attr.class "log" ]
            (List.map (\line -> li [] [ text line ]) snap.lg)
        , button
            [ Attr.type_ "button"
            , Attr.id "act"
            , Attr.class "act"
            , Attr.disabled (not myWait || snap.pa || model.menuOpen)
            , Events.onClick HumanTap
            ]
            [ span [ Attr.class "back" ] []
            , span [ Attr.class "al" ]
                [ b [ Attr.id "aw" ]
                    [ text
                        (if myWait then
                            "Tocca a te!"

                         else if snap.ov then
                            "Partita finita"

                         else if snap.ph == "timer" then
                            "Scarto del timer"

                         else if snap.ph == "jack" then
                            "Scarti del Jack Rosso"

                         else
                            case List.drop snap.tu snap.pl |> List.head of
                                Just p ->
                                    "Turno di " ++ p.n

                                Nothing ->
                                    ""
                        )
                    ]
                , small [ Attr.id "as" ]
                    [ text
                        (if myWait then
                            if String.isEmpty snap.ws then
                                "Tocca per scartare"

                            else
                                snap.ws

                         else if snap.pa then
                            "In pausa"

                         else if snap.md then
                            "Si aspetta una scelta…"

                         else
                            case List.drop snap.tu snap.pl |> List.head of
                                Just p ->
                                    if p.cpu then
                                        "Gioca la CPU…"

                                    else if snap.w >= 0 then
                                        "Aspettiamo che scarti…"

                                    else
                                        ""

                                Nothing ->
                                    ""
                        )
                    ]
                ]
            , span [ Attr.id "ac", Attr.class "acn" ]
                [ text
                    (case List.drop (if myWait then snap.w else snap.tu) snap.pl |> List.head of
                        Just p ->
                            if p.c >= 0 then
                                String.fromInt p.c

                            else
                                ""

                        Nothing ->
                            ""
                    )
                ]
            , span [ Attr.id "acb" ] [ text "" ]
            ]
        , p [ Attr.id "net", Attr.class "note" ]
            [ text
                ("Online · tavolo "
                    ++ codeLabel
                    ++ " · "
                    ++ String.fromInt peersN
                    ++ (if peersN == 1 then
                            " collegato"

                        else
                            " collegati"
                       )
                    ++ (if Guest.mySeat meId snap == Nothing then
                            " · stai guardando"

                        else
                            ""
                       )
                )
            ]
        , fxOverlays model
        , guestPromptOverlay model meId snap
        , if snap.pa && not model.menuOpen then
            guestPauseOverlay model meId snap

          else
            text ""
        , if model.menuOpen then
            guestMenuOverlay model meId snap

          else
            text ""
        ]


guestSeatChip : Model -> Int -> Int -> String -> Protocol.Snapshot -> Int -> Protocol.SeatView -> Html Msg
guestSeatChip model n me meId snap i seat =
    let
        pos =
            Fx.seatPct n me i

        alive =
            seat.c >= 0

        layers =
            if alive && seat.c > 0 then
                min 12 (ceiling (toFloat seat.c / 4))

            else
                0

        canTap =
            snap.w == i && Guest.mine meId i snap && not snap.pa

        takeHere =
            case model.fxOverlay.take of
                Just t ->
                    t.owner == i

                Nothing ->
                    False

        takeN =
            case model.fxOverlay.take of
                Just t ->
                    t.n

                Nothing ->
                    0
    in
    div
        ([ Attr.classList
            [ ( "seat", True )
            , ( "hum", not seat.cpu )
            , ( "me", Guest.mine meId i snap )
            , ( "turn", alive && i == snap.tu && not snap.ov )
            , ( "out", not alive )
            , ( "mine", canTap )
            , ( "got", takeHere )
            ]
         , Attr.attribute "data-seat" (String.fromInt i)
         , Attr.style "left" (String.fromFloat pos.x ++ "%")
         , Attr.style "top" (String.fromFloat pos.y ++ "%")
         ]
            ++ (if canTap then
                    [ Events.onClick HumanTap ]

                else
                    []
               )
        )
        [ div
            [ Attr.classList
                [ ( "dk", True )
                , ( "none", layers == 0 )
                ]
            ]
            (List.range 0 (layers - 1)
                |> List.map (\k -> Html.node "i" [ Attr.style "--k" (String.fromInt k) ] [])
            )
        , if takeHere then
            span [ Attr.class "fl" ] [ text ("+" ++ String.fromInt takeN) ]

          else
            text ""
        , div [ Attr.class "np" ]
            [ span [ Attr.class "nm" ] [ text seat.n ]
            , span [ Attr.class "ct" ]
                [ text
                    (if alive then
                        String.fromInt seat.c

                     else
                        "fuori"
                    )
                ]
            , span [ Attr.class "cdw" ] [ text "" ]
            ]
        ]


viewCardArr : Maybe Int -> Protocol.CardArr -> Int -> Html Msg
viewCardArr slapId c i =
    viewCard slapId { id = c.id, rank = c.r, suit = c.suit, special = c.sp } i


guestPromptOverlay : Model -> String -> Protocol.Snapshot -> Html Msg
guestPromptOverlay model meId snap =
    case snap.pr of
        Nothing ->
            text ""

        Just pr ->
            let
                seat =
                    case pr of
                        Protocol.PromptReg r ->
                            r.seat

                        Protocol.PromptSwap s ->
                            s.seat
            in
            if not (Guest.mine meId seat snap) || snap.pa || model.menuOpen then
                text ""

            else
                case pr of
                    Protocol.PromptReg r ->
                        let
                            d =
                                Ui.dialogSpec "prompt-rg-title"
                        in
                        div [ Attr.class "ov" ]
                            [ div (dialogAttrs model d)
                                [ dialogTitle d "Carta Regolamento"
                                , case r.stage of
                                    "pick" ->
                                        div []
                                            [ p []
                                                [ text
                                                    ("Pesca da "
                                                        ++ Maybe.withDefault "?" r.tn
                                                        ++ (case r.left of
                                                                Just left ->
                                                                    " (" ++ String.fromInt left ++ " rimaste)"

                                                                Nothing ->
                                                                    ""
                                                           )
                                                    )
                                                ]
                                            , div [ Attr.class "backs" ]
                                                (List.range 0 (Maybe.withDefault 0 r.tc - 1)
                                                    |> List.map
                                                        (\idx ->
                                                            button
                                                                [ Attr.type_ "button"
                                                                , Attr.class "bk"
                                                                , Attr.attribute "aria-label" (Ui.regBackLabel idx)
                                                                , Events.onClick (PickTarget idx)
                                                                ]
                                                                [ small [] [ text (String.fromInt (idx + 1)) ] ]
                                                        )
                                                )
                                            ]

                                    _ ->
                                        div []
                                            [ p [] [ text "Scegli quale carta giocare" ]
                                            , div [ Attr.class "pick" ]
                                                (List.indexedMap
                                                    (\idx ( card, from ) ->
                                                        button
                                                            [ Attr.type_ "button"
                                                            , Attr.class "pk"
                                                            , Attr.attribute "aria-label" ("Gioca carta da " ++ from)
                                                            , Events.onClick (PlayDrawnCard idx)
                                                            ]
                                                            [ viewCardArr Nothing card 0
                                                            , small [] [ text from ]
                                                            ]
                                                    )
                                                    r.cards
                                                )
                                            ]
                                ]
                            ]

                    Protocol.PromptSwap sp ->
                        let
                            d =
                                Ui.dialogSpec "prompt-swap-title"
                        in
                        div [ Attr.class "ov" ]
                            [ div (dialogAttrs model d)
                                [ dialogTitle d "Jack Rosso"
                                , p [] [ text "Tocca due mazzi per scambiarli, poi Fatto." ]
                                , div [ Attr.class "sw" ]
                                    (List.map
                                        (\j ->
                                            let
                                                selected =
                                                    model.swapSel == Just j

                                                nm =
                                                    List.drop j snap.pl
                                                        |> List.head
                                                        |> Maybe.map .n
                                                        |> Maybe.withDefault "?"

                                                count =
                                                    List.drop j snap.pl
                                                        |> List.head
                                                        |> Maybe.map .c
                                                        |> Maybe.withDefault 0
                                            in
                                            button
                                                [ Attr.type_ "button"
                                                , Attr.classList [ ( "swb", True ), ( "sel", selected ) ]
                                                , Attr.attribute "aria-label" (Ui.swapDeckLabel nm)
                                                , Attr.attribute "aria-pressed"
                                                    (if selected then
                                                        "true"

                                                     else
                                                        "false"
                                                    )
                                                , Events.onClick (SwapToggle j)
                                                ]
                                                [ span [] [ text nm ]
                                                , b [] [ text (String.fromInt count) ]
                                                ]
                                        )
                                        sp.el
                                    )
                                , button [ Attr.type_ "button", Attr.class "big", Events.onClick SwapFinish ] [ text "Fatto" ]
                                ]
                            ]


guestPauseOverlay : Model -> String -> Protocol.Snapshot -> Html Msg
guestPauseOverlay model meId snap =
    let
        d =
            Ui.dialogSpec "pause-title"

        minePz =
            snap.pi >= 0 && Guest.mine meId snap.pi snap
    in
    div [ Attr.class "ov" ]
        [ div (dialogAttrs model d)
            [ dialogTitle d "Pausa"
            , p []
                [ text
                    (if String.isEmpty snap.pz then
                        "Partita in pausa. Si riparte da sola entro 10 secondi."

                     else
                        snap.pz ++ " ha messo in pausa. Si riparte da sola entro 10 secondi."
                    )
                ]
            , if minePz then
                button [ Attr.type_ "button", Attr.class "big", Events.onClick Resume ] [ text "Riprendi" ]

              else
                text ""
            ]
        ]


guestMenuOverlay : Model -> String -> Protocol.Snapshot -> Html Msg
guestMenuOverlay model meId snap =
    let
        d =
            Ui.dialogSpec "pause-title"

        my =
            Guest.mySeat meId snap

        au =
            case my of
                Just i ->
                    List.drop i snap.pl |> List.head |> Maybe.map .au |> Maybe.withDefault False

                Nothing ->
                    False
    in
    div [ Attr.class "ov" ]
        [ div (dialogAttrs model d)
            [ dialogTitle d "Menu"
            , case my of
                Just _ ->
                    div [ Attr.class "opt" ]
                        [ span [] [ text "Autoplay" ]
                        , div [ Attr.class "seg" ]
                            [ segBool False "Tocchi tu" (not au) (SetAuto False)
                            , segBool True "Automatico" au (SetAuto True)
                            ]
                        ]

                Nothing ->
                    text ""
            , p [] [ text "La pausa dura al massimo 10 secondi. Se esci dal tavolo, al tuo posto gioca la CPU." ]
            , div [ Attr.class "row" ]
                ((case my of
                    Just _ ->
                        [ button [ Attr.type_ "button", Attr.class "big alt", Events.onClick GuestRequestPause ] [ text "Pausa" ] ]

                    Nothing ->
                        []
                 )
                    ++ [ button [ Attr.type_ "button", Attr.class "big", Events.onClick GuestDismissMenu ] [ text "Resta" ]
                       , button [ Attr.type_ "button", Attr.class "ghost", Events.onClick LeaveTable ] [ text "Esci dal tavolo" ]
                       ]
                )
            ]
        ]


viewGuestOver : Model -> Html Msg
viewGuestOver model =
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
    main_ [ Attr.class "shell" ]
        [ fxOverlays model
        , div [ Attr.class "ov" ]
            [ div
                (Attr.class "modal"
                    :: Transition.attributes "modal" model.motion
                    ++ Transition.events MotionMsg
                )
                [ h2 [] [ text ("Vince " ++ w ++ "!") ]
                , p [] [ text "Ha stracciato la camicia a tutti." ]
                , ol [ Attr.class "rank" ]
                    (List.map (\n -> li [] [ text n ]) rank)
                , if String.isEmpty st then
                    text ""

                  else
                    p [ Attr.class "st" ] [ text st ]
                , p [ Attr.class "st" ] [ text "Se il banco fa la rivincita, la partita riparte da sola." ]
                , button [ Attr.type_ "button", Attr.class "ghost", Events.onClick LeaveTable ] [ text "Esci dal tavolo" ]
                ]
            ]
        ]


viewTable : Model -> Html Msg
viewTable model =
    case App.match model.app of
        Nothing ->
            text ""

        Just m ->
            let
                seats =
                    Match.seats m

                n =
                    List.length seats

                me =
                    seats
                        |> List.indexedMap Tuple.pair
                        |> List.filter (\( _, s ) -> not s.cpu)
                        |> List.head
                        |> Maybe.map Tuple.first
                        |> Maybe.withDefault 0

                turn =
                    Match.nextSeat m

                waiting =
                    Match.isWaiting m

                claim =
                    Session.claimBanner m

                hot =
                    claim /= ""

                pile =
                    Match.center m

                topCards =
                    List.reverse (List.take 5 (List.reverse pile))
            in
            main_ [ Attr.id "game", Attr.class "shell game" ]
                [ header [ Attr.class "top" ]
                    [ div [ Attr.class "tbox" ]
                        [ span
                            [ Attr.id "tm"
                            , Attr.classList [ ( "low", model.tLeft <= 30 && not (Match.timerExpired m) ) ]
                            ]
                            [ text
                                (if Match.phase m == Match.Timer || Match.timerExpired m then
                                    "0:00"

                                 else
                                    Session.formatTimer (floor model.tLeft)
                                )
                            ]
                        , small [ Attr.id "tx" ]
                            [ text (String.fromInt (Match.discardX m) ++ " da scartare") ]
                        ]
                    , button [ Attr.type_ "button", Attr.id "pause", Attr.class "ic", Attr.attribute "aria-label" "Pausa e menu", Events.onClick PauseMenu ] [ text "II" ]
                    ]
                , div [ Attr.id "felt", Attr.class "felt" ]
                    (List.indexedMap (seatChip model n me turn m) seats
                        ++ [ div [ Attr.class "mid" ]
                                [ div [ Attr.id "pile", Attr.class "pile" ]
                                    (if List.isEmpty topCards then
                                        [ div [ Attr.class "empty" ] [ text "mazzo\nvuoto" ] ]

                                     else
                                        List.indexedMap (\i c -> viewCard model.slapId c i) topCards
                                    )
                                , div [ Attr.id "cnt", Attr.class "cnt" ]
                                    [ text
                                        (String.fromInt (List.length pile)
                                            ++ (if List.length pile == 1 then
                                                    " carta al centro"

                                                else
                                                    " carte al centro"
                                               )
                                            ++ (if Match.burned m > 0 then
                                                    " · " ++ String.fromInt (Match.burned m) ++ " bruciate"

                                                else
                                                    ""
                                               )
                                        )
                                    ]
                                ]
                           ]
                        ++ takeFlyNodes model n me
                    )
                , div
                    [ Attr.id "claim"
                    , Attr.classList [ ( "claim", True ), ( "hot", hot ) ]
                    ]
                    [ text claim ]
                , ol [ Attr.id "log", Attr.class "log" ]
                    (List.map (\line -> li [] [ text line ]) model.log)
                , button
                    [ Attr.type_ "button"
                    , Attr.id "act"
                    , Attr.class "act"
                    , Attr.disabled (not waiting || model.paused)
                    , Events.onClick HumanTap
                    ]
                    [ span [ Attr.class "back" ] []
                    , span [ Attr.class "al" ]
                        [ b [ Attr.id "aw" ] [ text (actTitle m waiting) ]
                        , small [ Attr.id "as" ]
                            [ text
                                (if waiting then
                                    "Tocca per scartare"

                                 else if model.paused then
                                    "In pausa"

                                 else
                                    actSubtitle m
                                )
                            ]
                        ]
                    , span [ Attr.id "ac", Attr.class "acn" ]
                        [ text
                            (seats
                                |> List.drop turn
                                |> List.head
                                |> Maybe.map (\s -> String.fromInt (List.length s.deck))
                                |> Maybe.withDefault ""
                            )
                        ]
                    , span [ Attr.id "acb" ]
                        [ if waiting && not model.paused then
                            afkCountdownBar model.afkLeft

                          else
                            text ""
                        ]
                    ]
                , fxOverlays model
                , promptOverlay model m
                , if model.menuOpen then
                    pauseOverlay model

                  else
                    text ""
                ]


actTitle : Match.Match -> Bool -> String
actTitle m waiting =
    if Match.isOver m then
        "Partita finita"

    else if waiting then
        "Tocca a " ++ Session.seatName m (Match.nextSeat m)

    else
        case Match.phase m of
            Match.Timer ->
                "Scarto del timer"

            Match.Jack ->
                "Scarti del Jack Rosso"

            Match.Play ->
                "Turno di " ++ Session.seatName m (Match.nextSeat m)


actSubtitle : Match.Match -> String
actSubtitle m =
    let
        i =
            Match.nextSeat m

        cpu =
            seatIsCpu m i
    in
    if Match.prompt m /= Nothing then
        "Si aspetta una scelta…"

    else if cpu then
        "Gioca la CPU…"

    else
        "Aspettiamo che scarti…"


seatChip : Model -> Int -> Int -> Int -> Match.Match -> Int -> Match.Seat -> Html Msg
seatChip model n me turn m i seat =
    let
        pos =
            Fx.seatPct n me i

        alive =
            seat.alive

        layers =
            if alive && List.length seat.deck > 0 then
                min 12 (ceiling (toFloat (List.length seat.deck) / 4))

            else
                0

        canTap =
            Match.isWaiting m && i == turn && not seat.cpu

        showAfk =
            afkSeatIndex model m == Just i

        takeHere =
            case model.fxOverlay.take of
                Just t ->
                    t.owner == i

                Nothing ->
                    False

        takeN =
            case model.fxOverlay.take of
                Just t ->
                    t.n

                Nothing ->
                    0
    in
    div
        ([ Attr.classList
            [ ( "seat", True )
            , ( "hum", not seat.cpu )
            , ( "turn", alive && i == turn && not (Match.isOver m) )
            , ( "out", not alive )
            , ( "mine", canTap )
            , ( "got", takeHere )
            ]
         , Attr.attribute "data-seat" (String.fromInt i)
         , Attr.style "left" (String.fromFloat pos.x ++ "%")
         , Attr.style "top" (String.fromFloat pos.y ++ "%")
         ]
            ++ (if canTap then
                    [ Events.onClick HumanTap ]

                else
                    []
               )
        )
        [ div
            [ Attr.classList
                [ ( "dk", True )
                , ( "none", layers == 0 )
                ]
            ]
            (List.range 0 (layers - 1)
                |> List.map (\k -> Html.node "i" [ Attr.style "--k" (String.fromInt k) ] [])
            )
        , if takeHere then
            span [ Attr.class "fl" ] [ text ("+" ++ String.fromInt takeN) ]

          else
            text ""
        , div [ Attr.class "np" ]
            [ span [ Attr.class "nm" ] [ text seat.name ]
            , span [ Attr.class "ct" ]
                [ text
                    (if alive then
                        String.fromInt (List.length seat.deck)

                     else
                        "fuori"
                    )
                ]
            , span [ Attr.class "cdw" ]
                [ if showAfk then
                    afkCountdownBar model.afkLeft

                  else
                    text ""
                ]
            ]
        ]


viewCard : Maybe Int -> Match.Card -> Int -> Html Msg
viewCard slapId c i =
    let
        red =
            c.suit == "♥" || c.suit == "♦"

        slap =
            slapId == Just c.id

        cls =
            String.join " "
                [ "card"
                , "slot"
                , if c.rank == "JK" then
                    "jk"

                  else if c.rank == "RG" then
                    "rg"

                  else if red then
                    "red"

                  else
                    ""
                , if c.special then
                    "sp"

                  else
                    ""
                , if slap then
                    "in"

                  else
                    ""
                ]

        label =
            if c.rank == "JK" then
                "JOLLY"

            else if c.rank == "RG" then
                "§"

            else
                c.rank ++ c.suit
    in
    div
        [ Attr.class cls
        , Attr.style "--o" (String.fromInt i)
        , Attr.style "--r" (String.fromInt (modBy 11 (i * 3) - 5) ++ "deg")
        ]
        [ text label ]


promptOverlay : Model -> Match.Match -> Html Msg
promptOverlay model m =
    case Match.prompt m of
        Nothing ->
            text ""

        Just prompt ->
            let
                seat =
                    Maybe.withDefault -1 (Session.promptSeat m)

                human =
                    not (seatIsCpu m seat) && not (seatIsAuto model seat)
            in
            if not human || model.paused then
                text ""

            else
                case prompt of
                    Regolamento r ->
                        let
                            d =
                                Ui.dialogSpec "prompt-rg-title"
                        in
                        div [ Attr.class "ov" ]
                            [ div (dialogAttrs model d)
                                [ dialogTitle d "Carta Regolamento"
                                , afkModalBar model.afkLeft
                                , case r.stage of
                                    Pick ->
                                        let
                                            t =
                                                List.drop r.ti r.targets |> List.head |> Maybe.withDefault -1

                                            deckLen =
                                                Match.seats m
                                                    |> List.drop t
                                                    |> List.head
                                                    |> Maybe.map (\s -> List.length s.deck)
                                                    |> Maybe.withDefault 0
                                        in
                                        div []
                                            [ p []
                                                [ text
                                                    ("Pesca da "
                                                        ++ Session.seatName m t
                                                        ++ " ("
                                                        ++ String.fromInt r.left
                                                        ++ " rimaste)"
                                                    )
                                                ]
                                            , div [ Attr.class "backs" ]
                                                (List.range 0 (deckLen - 1)
                                                    |> List.map
                                                        (\idx ->
                                                            button
                                                                [ Attr.type_ "button"
                                                                , Attr.class "bk"
                                                                , Attr.attribute "aria-label" (Ui.regBackLabel idx)
                                                                , Events.onClick (PickTarget idx)
                                                                ]
                                                                [ small [] [ text (String.fromInt (idx + 1)) ] ]
                                                        )
                                                )
                                            ]

                                    RegPlay ->
                                        div []
                                            [ p [] [ text "Scegli quale carta giocare" ]
                                            , div [ Attr.class "pick" ]
                                                (List.indexedMap
                                                    (\idx drawn ->
                                                        button
                                                            [ Attr.type_ "button"
                                                            , Attr.class "pk"
                                                            , Attr.attribute "aria-label"
                                                                ("Gioca carta da " ++ Session.seatName m drawn.from)
                                                            , Events.onClick (PlayDrawnCard idx)
                                                            ]
                                                             [ viewCard Nothing drawn.card 0
                                                             , small [] [ text (Session.seatName m drawn.from) ]
                                                             ]
                                                    )
                                                    r.drawn
                                                )
                                            ]
                                ]
                            ]

                    Swap sp ->
                        let
                            d =
                                Ui.dialogSpec "prompt-swap-title"
                        in
                        div [ Attr.class "ov" ]
                            [ div (dialogAttrs model d)
                                [ dialogTitle d "Jack Rosso"
                                , afkModalBar model.afkLeft
                                , p [] [ text "Tocca due mazzi per scambiarli, poi Fatto." ]
                                , div [ Attr.class "sw" ]
                                    (List.map
                                        (\j ->
                                            let
                                                selected =
                                                    model.swapSel == Just j

                                                nm =
                                                    Session.seatName m j

                                                count =
                                                    Match.seats m
                                                        |> List.drop j
                                                        |> List.head
                                                        |> Maybe.map (\s -> List.length s.deck)
                                                        |> Maybe.withDefault 0
                                            in
                                            button
                                                [ Attr.type_ "button"
                                                , Attr.classList [ ( "swb", True ), ( "sel", selected ) ]
                                                , Attr.attribute "aria-label" (Ui.swapDeckLabel nm)
                                                , Attr.attribute "aria-pressed"
                                                    (if selected then
                                                        "true"

                                                     else
                                                        "false"
                                                    )
                                                , Events.onClick (SwapToggle j)
                                                ]
                                                [ span [] [ text nm ]
                                                , b [] [ text (String.fromInt count) ]
                                                ]
                                        )
                                        sp.eligible
                                    )
                                , button [ Attr.type_ "button", Attr.class "big", Events.onClick SwapFinish ] [ text "Fatto" ]
                                ]
                            ]


pauseOverlay : Model -> Html Msg
pauseOverlay model =
    let
        d =
            Ui.dialogSpec "pause-title"
    in
    div [ Attr.class "ov" ]
        [ div (dialogAttrs model d)
            [ dialogTitle d "Pausa"
            , afkModalBar model.afkLeft
            , p [] [ text "La pausa dura al massimo 10 secondi: poi si riparte." ]
            , speedSeg "Velocità della CPU" model.settings.speed SetSpeed
            , div [ Attr.class "opt" ]
                [ span [] [ text "Autoplay" ]
                , div [ Attr.class "seg" ]
                    [ segBool False "Tocchi tu" (not model.settings.auto) (SetAuto False)
                    , segBool True "Automatico" model.settings.auto (SetAuto True)
                    ]
                ]
            , div [ Attr.class "row" ]
                [ button [ Attr.type_ "button", Attr.class "big", Events.onClick Resume ] [ text "Riprendi" ]
                , button
                    [ Attr.type_ "button"
                    , Attr.class "ghost"
                    , Events.onClick
                        (if model.mode == Online then
                            LeaveTable

                         else
                            QuitToSetup
                        )
                    ]
                    [ text "Esci dalla partita" ]
                ]
            ]
        ]


viewOver : Model -> Html Msg
viewOver model =
    let
        w =
            Maybe.withDefault "Nessuno" model.winnerName
    in
    main_ [ Attr.class "shell" ]
        [ fxOverlays model
        , div [ Attr.class "ov" ]
            [ div
                (Attr.class "modal"
                    :: Transition.attributes "modal" model.motion
                    ++ Transition.events MotionMsg
                )
                [ h2 [] [ text "Partita finita" ]
                , p [] [ text ("Vince " ++ w ++ ".") ]
                , ol [ Attr.class "rank" ]
                    (case App.match model.app of
                        Just m ->
                            Match.seats m
                                |> List.sortBy
                                    (\s ->
                                        if s.alive then
                                            -99

                                        else
                                            -s.outOrder
                                    )
                                |> List.map (\s -> li [] [ text s.name ])

                        Nothing ->
                            []
                    )
                , if isOnlineHost model then
                    button [ Attr.type_ "button", Attr.class "big", Attr.id "again", Events.onClick RematchOnline ] [ text "Ancora una" ]

                  else
                    text ""
                , button
                    [ Attr.type_ "button"
                    , Attr.class "big"
                    , Events.onClick
                        (if model.mode == Online then
                            LeaveTable

                         else
                            QuitToSetup
                        )
                    ]
                    [ text
                        (if model.mode == Online then
                            "Esci dal tavolo"

                         else
                            "Torna al setup"
                        )
                    ]
                ]
            ]
        ]


fxOverlays : Model -> Html Msg
fxOverlays model =
    div []
        [ case model.fxOverlay.toast of
            Just t ->
                div
                    (Attr.classList [ ( "toast", True ), ( "on", True ) ]
                        :: Attr.attribute "aria-live" "assertive"
                        :: Transition.attributes "toast" model.motion
                        ++ Transition.events MotionMsg
                    )
                    [ b [] (toastLetters t.big 35)
                    , if String.isEmpty t.sub then
                        text ""

                      else
                        Html.node "em" [] [ text t.sub ]
                    ]

            Nothing ->
                text ""
        , case model.fxOverlay.shout of
            Just w ->
                case shoutSpec w of
                    Just ( label, cls ) ->
                        div
                            (Attr.class ("sh " ++ cls)
                                :: Transition.attributes "shout" model.motion
                                ++ Transition.events MotionMsg
                            )
                            [ div [ Attr.class "rays" ] []
                            , div [ Attr.class "tx" ]
                                (toastLetters label
                                    (if cls == "c" then
                                        24

                                     else
                                        60
                                    )
                                )
                            ]

                    Nothing ->
                        text ""

            Nothing ->
                text ""
        , case model.fxOverlay.jackpot of
            Just lv ->
                div
                    [ Attr.classList
                        [ ( "jp", True )
                        , ( "gold", lv > 1 )
                        ]
                    ]
                    (jackpotLetters
                        (if lv > 1 then
                            "MAZZETTO D'ORO!"

                         else
                            "BEL MAZZETTO!"
                        )
                        45
                        (if lv > 1 then
                            Just jackpotRainbow

                         else
                            Nothing
                        )
                    )

            Nothing ->
                text ""
        , div [] (sparkNodes model)
        ]


sparkNodes : Model -> List (Html Msg)
sparkNodes model =
    let
        fromJackpot =
            case model.fxOverlay.jackpot of
                Just lv ->
                    if Fx.jackpotParticlesEnabled model.reducedMotion then
                        Just (Fx.jackpotSparkSpec lv)

                    else
                        Nothing

                Nothing ->
                    Nothing

        fromShout =
            case model.fxOverlay.shout of
                Just w ->
                    if Fx.sparksEnabled model.reducedMotion then
                        Fx.shoutSparkSpec w

                    else
                        Nothing

                Nothing ->
                    Nothing

        spec =
            case fromJackpot of
                Just s ->
                    Just s

                Nothing ->
                    fromShout
    in
    case spec of
        Nothing ->
            []

        Just s ->
            List.range 0 (s.n - 1)
                |> List.map (sparkNode s.colors)


sparkNode : List String -> Int -> Html Msg
sparkNode colors k =
    let
        angle =
            turns (toFloat k * 0.6180339887)

        radius =
            90 + toFloat (modBy 5 k) * 26

        dx =
            cos angle * radius

        dy =
            sin angle * radius * 0.7

        dur =
            700 + modBy 5 k * 100

        rot =
            modBy 200 (k * 37)

        color =
            case List.drop (modBy (max 1 (List.length colors)) k) colors of
                c :: _ ->
                    c

                [] ->
                    "#ffe066"

        glyph =
            if modBy 3 k == 0 then
                "★"

            else
                "✦"
    in
    span
        [ Attr.class "star"
        , Attr.style "color" color
        , Attr.style "font-size" (String.fromInt (10 + modBy 16 k) ++ "px")
        , Attr.style "--dx" (String.fromFloat dx ++ "px")
        , Attr.style "--dy" (String.fromFloat dy ++ "px")
        , Attr.style "--dur" (String.fromInt dur ++ "ms")
        , Attr.style "--rot" (String.fromInt rot ++ "deg")
        ]
        [ text glyph ]


jackpotRainbow : List String
jackpotRainbow =
    [ "#ffe066", "#ff8a3d", "#ff5c8a", "#c77dff", "#4fc3ff", "#7ee081" ]


jackpotLetters : String -> Int -> Maybe (List String) -> List (Html Msg)
jackpotLetters s step colors =
    String.toList s
        |> List.indexedMap
            (\k ch ->
                if ch == ' ' then
                    span [ Attr.class "sp" ] [ text " " ]

                else
                    let
                        colorStyle =
                            case colors of
                                Just cols ->
                                    case List.drop (modBy (max 1 (List.length cols)) k) cols of
                                        c :: _ ->
                                            [ Attr.style "color" c ]

                                        [] ->
                                            []

                                Nothing ->
                                    []
                    in
                    span
                        ([ Attr.style "--d" (String.fromInt (k * step) ++ "ms")
                         , Attr.style "--k" (String.fromInt k)
                         ]
                            ++ colorStyle
                        )
                        [ text (String.fromChar ch) ]
            )


hasOverlayVisual : Fx.Overlay -> Bool
hasOverlayVisual o =
    o.toast /= Nothing || o.shout /= Nothing || o.take /= Nothing || o.jackpot /= Nothing


mergeFxOverlay : Fx.Overlay -> Fx.Overlay -> Fx.Overlay
mergeFxOverlay incoming current =
    if not (hasOverlayVisual incoming) then
        current

    else
        { toast =
            case incoming.toast of
                Just t ->
                    Just t

                Nothing ->
                    current.toast
        , shout =
            case incoming.shout of
                Just w ->
                    Just w

                Nothing ->
                    current.shout
        , take =
            case incoming.take of
                Just t ->
                    Just t

                Nothing ->
                    current.take
        , jackpot =
            case incoming.jackpot of
                Just lv ->
                    Just lv

                Nothing ->
                    current.jackpot
        }


overlayClearMs : Speed -> Fx.Overlay -> Int
overlayClearMs tk overlay =
    let
        showMs =
            max (Fx.tkMs tk).show
                (if overlay.shout /= Nothing then
                    1350

                 else
                    0
                )

        takeMs =
            case overlay.take of
                Just t ->
                    Fx.scheduleHold tk [ Fx.Take t ]

                Nothing ->
                    0

        jackpotMs =
            if overlay.jackpot /= Nothing then
                2100

            else
                0
    in
    max showMs (max takeMs jackpotMs)


takeFlyNodes : Model -> Int -> Int -> List (Html Msg)
takeFlyNodes model n me =
    case model.fxOverlay.take of
        Nothing ->
            []

        Just t ->
            if not (Fx.takeFlyEnabled model.reducedMotion) then
                []

            else
                let
                    target =
                        Fx.seatPct n me t.owner

                    flyMs =
                        (Fx.tkMs model.settings.tk).fly

                    count =
                        min 8 (max 1 t.n)
                in
                List.range 0 (count - 1)
                    |> List.map
                        (\k ->
                            div
                                [ Attr.class "fly"
                                , Attr.style "--tx" (String.fromFloat target.x ++ "%")
                                , Attr.style "--ty" (String.fromFloat target.y ++ "%")
                                , Attr.style "--fly" (String.fromInt flyMs ++ "ms")
                                , Attr.style "--d"
                                    (String.fromInt
                                        (round (toFloat (count - 1 - k) * toFloat flyMs * 0.1))
                                        ++ "ms"
                                    )
                                , Attr.style "--rot" (String.fromInt (18 + k * 6) ++ "deg")
                                ]
                                [ div [ Attr.class "dk" ]
                                    [ Html.node "i" [ Attr.style "--k" "0" ] [] ]
                                ]
                        )


toastLetters : String -> Int -> List (Html Msg)
toastLetters s step =
    String.toList s
        |> List.indexedMap
            (\k ch ->
                if ch == ' ' then
                    span [ Attr.class "sp" ] [ text " " ]

                else
                    span
                        [ Attr.style "--d" (String.fromInt (k * step) ++ "ms")
                        , Attr.style "--k" (String.fromInt k)
                        ]
                        [ text (String.fromChar ch) ]
            )


shoutSpec : String -> Maybe ( String, String )
shoutSpec w =
    case w of
        "culo" ->
            Just ( "PIGLIATO 'NTO CULU", "c" )

        "papi" ->
            Just ( "PAPI", "p" )

        "mama" ->
            Just ( "MAMACITA", "m" )

        "dead" ->
            Just ( "DEATH PEOPLE", "d" )

        _ ->
            Nothing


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
