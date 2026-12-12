module Page.Table.Host exposing
    ( Config
    , Deal
    , Effect(..)
    , Model
    , Msg(..)
    , Session
    , ViewConfig
    , begin
    , effectsToCmd
    , emptyModel
    , match
    , rematch
    , sessionOf
    , step
    , subscriptions
    , update
    , view
    , withMatch
    , withSession
    )

{-| Host Table page TEA: Match + host chrome + protocol + online session.
Pure play loop is `begin`/`rematch`/`step` + Effect (test seam); `update` maps Effect → Cmd (incl. Broadcast).
-}

import Anim.Engine.Transition as Transition
import Browser.Dom as Dom
import Domain.Match as Match exposing (Match)
import Html exposing (Html)
import Json.Encode as Encode
import Local.Fx as Fx
import Local.Settings as Settings exposing (Settings, Speed(..))
import Local.Session as Session
import Local.Ui as Ui
import Online.Connection as Conn exposing (Connection, Role(..))
import Online.Host as Host
import Online.Protocol as Protocol
import Page.Table.Felt as Felt
import Page.Table.Pacing as Pacing
import Ports
import Process
import Task
import Time


type alias Session =
    { connection : Connection
    , onlineCode : String
    , onlineStatus : String
    , hostRetries : Int
    , remoteHostId : Maybe String
    , hostGoneArmed : Bool
    , hostGoneCheck : Int
    }


type alias Model =
    { match : Match
    , paused : Bool
    , menuOpen : Bool
    , tLeft : Float
    , scheduleId : Int
    , scheduleLeft : Maybe Float
    , afkLeft : Maybe Float
    , winnerName : Maybe String
    , fxOverlay : Fx.Overlay
    , fxGen : Int
    , slapId : Maybe Int
    , log : List String
    , swapSel : Maybe Int
    , seed : Int
    , waitSeq : Int
    , fxq : List Protocol.FxEvent
    , pauseSeat : Int
    , episode : String
    , seq : Int
    , bindings : List Host.Binding
    , cpuFill : Int
    , lastSent : Float
    , connection : Connection
    , onlineCode : String
    , onlineStatus : String
    , hostRetries : Int
    , remoteHostId : Maybe String
    , hostGoneArmed : Bool
    , hostGoneCheck : Int
    }


type alias Config =
    { settings : Settings
    , autoForSeat : Int -> Bool
    }


type alias ViewConfig msg =
    { toMsg : Msg -> msg
    , setSpeed : Speed -> msg
    , setAuto : Bool -> msg
    , leaveTable : msg
    , motionMsg : Transition.AnimMsg -> msg
    , settings : Settings
    , motion : Transition.AnimState
    , reducedMotion : Bool
    , autoForSeat : Int -> Bool
    }


type alias Deal =
    { plans : List Host.SeatPlan
    , seed : Int
    , minSeconds : Maybe Int
    , scheduleId : Int
    , fxGen : Int
    }


type Msg
    = Scheduled Int
    | Clock Float
    | HumanTap
    | Answer Match.Answer
    | Resume Bool
    | ClearFx Int
    | AutoKick
    | Pause { pauseSeat : Int }
    | Commit Match Bool
    | PauseMenu { pauseSeat : Int }
    | SwapToggle Int
    | SwapFinish
    | PickTarget Int
    | PlayDrawnCard Int
    | FocusNoOp
    | MarkSent Float
    | PublishPresence Float
    | PeerLeaveAfterClosed


type Effect
    = Schedule Int Int
    | Media (List Encode.Value)
    | Focus String
    | SleepClearFx Int Int
    | Broadcast


idleSession : Session
idleSession =
    { connection = Conn.idle
    , onlineCode = ""
    , onlineStatus = ""
    , hostRetries = 0
    , remoteHostId = Nothing
    , hostGoneArmed = False
    , hostGoneCheck = 0
    }


emptyModel : Model
emptyModel =
    withMatch (Match.deal { names = [ "A", "B" ], dealer = 0, deck = Match.buildDeck })


withMatch : Match -> Model
withMatch m =
    withSession idleSession
        { match = m
        , paused = False
        , menuOpen = False
        , tLeft = toFloat (Match.timerSet m)
        , scheduleId = 0
        , scheduleLeft = Nothing
        , afkLeft = Nothing
        , winnerName = Nothing
        , fxOverlay = Fx.emptyOverlay
        , fxGen = 0
        , slapId = Nothing
        , log = []
        , swapSel = Nothing
        , seed = 1
        , waitSeq = 0
        , fxq = []
        , pauseSeat = -1
        , episode = ""
        , seq = 0
        , bindings = []
        , cpuFill = 0
        , lastSent = 0
        , connection = Conn.idle
        , onlineCode = ""
        , onlineStatus = ""
        , hostRetries = 0
        , remoteHostId = Nothing
        , hostGoneArmed = False
        , hostGoneCheck = 0
        }


withSession : Session -> Model -> Model
withSession s model =
    { model
        | connection = s.connection
        , onlineCode = s.onlineCode
        , onlineStatus = s.onlineStatus
        , hostRetries = s.hostRetries
        , remoteHostId = s.remoteHostId
        , hostGoneArmed = s.hostGoneArmed
        , hostGoneCheck = s.hostGoneCheck
    }


match : Model -> Match
match model =
    model.match


sessionOf : Model -> Session
sessionOf model =
    { connection = model.connection
    , onlineCode = model.onlineCode
    , onlineStatus = model.onlineStatus
    , hostRetries = model.hostRetries
    , remoteHostId = model.remoteHostId
    , hostGoneArmed = model.hostGoneArmed
    , hostGoneCheck = model.hostGoneCheck
    }



-- BEGIN / REMATCH


begin : Config -> Deal -> Session -> List Host.Binding -> Int -> ( Model, List Effect )
begin _ deal session bindings cpuFill =
    dealMatch deal session bindings cpuFill


rematch : Config -> Deal -> Session -> List Host.Binding -> Int -> Model -> ( Model, List Effect )
rematch _ deal session bindings cpuFill _ =
    dealMatch deal session bindings cpuFill


dealMatch : Deal -> Session -> List Host.Binding -> Int -> ( Model, List Effect )
dealMatch deal session bindings cpuFill =
    let
        plans =
            deal.plans

        n =
            List.length plans

        seed1 =
            modBy 2147483647 (deal.seed * 1103515245 + 12345)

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
                , minSeconds = deal.minSeconds
                }

        episode =
            "e" ++ String.fromInt seed1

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
            deal.scheduleId + 1

        model =
            withSession session
                { match = m0
                , paused = False
                , menuOpen = False
                , tLeft = toFloat (Match.timerSet m0)
                , scheduleId = sid
                , scheduleLeft = Just 900
                , afkLeft = Nothing
                , winnerName = Nothing
                , fxOverlay = Fx.emptyOverlay
                , fxGen = deal.fxGen
                , slapId = Nothing
                , log = logs
                , swapSel = Nothing
                , seed = seed1
                , waitSeq = 0
                , fxq = []
                , pauseSeat = -1
                , episode = episode
                , seq = 0
                , bindings = bindings
                , cpuFill = cpuFill
                , lastSent = 0
                , connection = session.connection
                , onlineCode = session.onlineCode
                , onlineStatus = session.onlineStatus
                , hostRetries = session.hostRetries
                , remoteHostId = session.remoteHostId
                , hostGoneArmed = session.hostGoneArmed
                , hostGoneCheck = session.hostGoneCheck
                }
    in
    ( model, [ Schedule sid 900, Broadcast ] )



-- UPDATE


step : Msg -> Config -> Model -> ( Model, List Effect )
step msg cfg model =
    case msg of
        Scheduled sid ->
            if sid /= model.scheduleId then
                ( model, [] )

            else
                runSchedule cfg model

        Clock dt ->
            tickClock dt cfg model

        HumanTap ->
            humanTap cfg model

        Answer ans ->
            applyAnswer ans cfg model

        Resume auto ->
            resumePlay auto cfg { model | menuOpen = False }

        ClearFx gen ->
            if gen /= model.fxGen then
                ( model, [] )

            else
                ( { model | fxOverlay = Fx.emptyOverlay }, [] )

        AutoKick ->
            autoKick cfg model

        Pause { pauseSeat } ->
            pauseNow pauseSeat model

        PauseMenu { pauseSeat } ->
            let
                ( model1, effects ) =
                    if model.paused then
                        ( { model | menuOpen = True }, [ Focus (Ui.dialogSpec "pause-title").focusId ] )

                    else
                        let
                            ( m2, fx ) =
                                pauseNow pauseSeat model
                        in
                        ( { m2 | menuOpen = True }, Focus (Ui.dialogSpec "pause-title").focusId :: fx )
            in
            ( model1, effects )

        Commit next reschedule ->
            afterMatch cfg model next reschedule

        SwapToggle j ->
            swapToggle j cfg model

        SwapFinish ->
            applyAnswer Match.Done cfg { model | swapSel = Nothing }

        PickTarget idx ->
            applyAnswer (Match.PickFromTarget idx) cfg model

        PlayDrawnCard idx ->
            applyAnswer (Match.PlayDrawn idx) cfg model

        FocusNoOp ->
            ( model, [] )

        MarkSent t ->
            ( { model | lastSent = t }, [] )

        PublishPresence _ ->
            ( model, [] )

        PeerLeaveAfterClosed ->
            ( model, [] )


update : Msg -> Config -> Model -> ( Model, Cmd Msg )
update msg cfg model =
    case msg of
        PublishPresence t ->
            ( model
            , Ports.peerCmd
                (Conn.encodePresence (Conn.trimDisplayName cfg.settings.oname) Conn.Host t)
            )

        PeerLeaveAfterClosed ->
            ( model, Ports.peerCmd Conn.encodeLeave )

        _ ->
            let
                ( model1, effects ) =
                    step msg cfg model

                model2 =
                    applyState (Pacing.armSchedule (pacingEffects effects) (toState model1)) model1
            in
            effectsToCmd cfg model2 effects


effectsToCmd : Config -> Model -> List Effect -> ( Model, Cmd Msg )
effectsToCmd cfg model effects =
    let
        foldEffect e ( mAcc, cmds ) =
            case e of
                Schedule sid ms ->
                    ( mAcc
                    , (Process.sleep (toFloat ms) |> Task.perform (\_ -> Scheduled sid)) :: cmds
                    )

                Media vals ->
                    ( mAcc, Cmd.batch (List.map Ports.mediaCmd vals) :: cmds )

                Focus id ->
                    ( mAcc, Task.attempt (\_ -> FocusNoOp) (Dom.focus id) :: cmds )

                SleepClearFx gen ms ->
                    ( mAcc
                    , (Process.sleep (toFloat ms) |> Task.perform (\_ -> ClearFx gen)) :: cmds
                    )

                Broadcast ->
                    let
                        ( m2, bcmd ) =
                            broadcast cfg mAcc
                    in
                    ( m2, bcmd :: cmds )

        ( finalModel, cmdList ) =
            List.foldl foldEffect ( model, [] ) effects
    in
    ( finalModel, Cmd.batch (List.reverse cmdList) )


broadcast : Config -> Model -> ( Model, Cmd Msg )
broadcast cfg model =
    let
        ( snap, seq1 ) =
            Host.makeSnapshot
                { match = model.match
                , bindings = model.bindings
                , episode = model.episode
                , seq = model.seq
                , tk = Settings.speedToString cfg.settings.tk
                , tLeft = model.tLeft
                , paused = model.paused
                , pauseSeat = model.pauseSeat
                , modal = model.menuOpen || Match.isPrompting model.match
                , log = model.log
                , afkLeft = model.afkLeft
                , waitSeq = model.waitSeq
                , fx = model.fxq
                , go =
                    if Match.isOver model.match then
                        Just
                            { w = Maybe.withDefault "Nessuno" model.winnerName
                            , rank = List.map .name (Match.seats model.match)
                            , st = ""
                            }

                    else
                        Nothing
                }
    in
    ( { model | seq = seq1, fxq = [] }
    , Cmd.batch
        [ Ports.peerCmd (Host.encodeEmitSt snap)
        , Task.perform (\p -> MarkSent (toFloat (Time.posixToMillis p))) Time.now
        ]
    )


subscriptions : Model -> Sub Msg
subscriptions _ =
    Pacing.subscriptions Clock


swapToggle : Int -> Config -> Model -> ( Model, List Effect )
swapToggle j cfg model =
    case model.swapSel of
        Nothing ->
            ( { model | swapSel = Just j }, [] )

        Just a ->
            if a == j then
                ( { model | swapSel = Nothing }, [] )

            else
                applyAnswer (Match.SwapSeats a j) cfg { model | swapSel = Nothing }



-- SCHEDULE / AFTER


autoKick : Config -> Model -> ( Model, List Effect )
autoKick cfg model =
    let
        m =
            model.match

        promptI =
            Maybe.withDefault -1 (Session.promptSeat m)
    in
    if Match.isPrompting m && not (seatIsCpu m promptI) && cfg.autoForSeat promptI then
        afterMatch cfg model (Match.autoResolve m) True

    else if Match.isWaiting m && cfg.autoForSeat (Match.nextSeat m) then
        afterMatch cfg model (Match.apply Match.Step { m | waiting = False }) True

    else
        ( model, [] )


runSchedule : Config -> Model -> ( Model, List Effect )
runSchedule cfg model =
    applyOutcome model (Pacing.runSchedule (pacingCfg cfg) (toState model))


afterMatch : Config -> Model -> Match -> Bool -> ( Model, List Effect )
afterMatch cfg prevModel m reschedule =
    applyOutcome prevModel (Pacing.afterMatch (pacingCfg cfg) (toState prevModel) m reschedule)


humanTap : Config -> Model -> ( Model, List Effect )
humanTap cfg model =
    if model.paused || model.menuOpen || Match.isOver model.match || not (Match.isWaiting model.match) then
        ( model, [] )

    else
        let
            m =
                model.match
        in
        afterMatch cfg model (Match.apply Match.Step { m | waiting = False }) True


applyAnswer : Match.Answer -> Config -> Model -> ( Model, List Effect )
applyAnswer ans cfg model =
    if model.paused || Match.isOver model.match then
        ( model, [] )

    else
        afterMatch cfg model (Match.apply (Match.Answer ans) model.match) True


pauseNow : Int -> Model -> ( Model, List Effect )
pauseNow pauseSeat model =
    if model.paused || Match.isOver model.match then
        ( model, [] )

    else
        ( { model
            | paused = True
            , afkLeft = Just (toFloat Match.afkMs)
            , pauseSeat = pauseSeat
            , log = pushLog "Pausa (max 10 secondi)." model.log
          }
        , [ Broadcast ]
        )


resumePlay : Bool -> Config -> Model -> ( Model, List Effect )
resumePlay auto cfg model =
    let
        cleared =
            if model.paused then
                { model | pauseSeat = -1 }

            else
                model
    in
    applyOutcome cleared (Pacing.resumePlay auto (pacingCfg cfg) (toState cleared))


tickClock : Float -> Config -> Model -> ( Model, List Effect )
tickClock dtMs cfg model =
    applyOutcome model (Pacing.tickClock dtMs (pacingCfg cfg) (toState model))


pacingCfg : Config -> Pacing.Config
pacingCfg cfg =
    { settings = cfg.settings
    , autoForSeat = cfg.autoForSeat
    }


toState : Model -> Pacing.State
toState model =
    { match = model.match
    , paused = model.paused
    , menuOpen = model.menuOpen
    , tLeft = model.tLeft
    , scheduleId = model.scheduleId
    , scheduleLeft = model.scheduleLeft
    , afkLeft = model.afkLeft
    , swapSel = model.swapSel
    , winnerName = model.winnerName
    , fxOverlay = model.fxOverlay
    , fxGen = model.fxGen
    , slapId = model.slapId
    , log = model.log
    }


applyState : Pacing.State -> Model -> Model
applyState s model =
    { model
        | match = s.match
        , paused = s.paused
        , menuOpen = s.menuOpen
        , tLeft = s.tLeft
        , scheduleId = s.scheduleId
        , scheduleLeft = s.scheduleLeft
        , afkLeft = s.afkLeft
        , swapSel = s.swapSel
        , winnerName = s.winnerName
        , fxOverlay = s.fxOverlay
        , fxGen = s.fxGen
        , slapId = s.slapId
        , log = s.log
    }


fromPacingEffect : Pacing.Effect -> Effect
fromPacingEffect e =
    case e of
        Pacing.Schedule sid ms ->
            Schedule sid ms

        Pacing.Media vals ->
            Media vals

        Pacing.Focus id ->
            Focus id

        Pacing.SleepClearFx gen ms ->
            SleepClearFx gen ms


pacingEffects : List Effect -> List Pacing.Effect
pacingEffects effects =
    List.filterMap
        (\e ->
            case e of
                Schedule sid ms ->
                    Just (Pacing.Schedule sid ms)

                Media vals ->
                    Just (Pacing.Media vals)

                Focus id ->
                    Just (Pacing.Focus id)

                SleepClearFx gen ms ->
                    Just (Pacing.SleepClearFx gen ms)

                Broadcast ->
                    Nothing
        )
        effects


applyOutcome : Model -> Pacing.Outcome -> ( Model, List Effect )
applyOutcome model outcome =
    let
        model1 =
            applyState outcome.state model

        model2 =
            if List.isEmpty outcome.gated then
                model1

            else
                { model1 | fxq = model1.fxq ++ Host.fxFromLocal outcome.gated }

        model3 =
            if outcome.beganWait then
                { model2 | waitSeq = model2.seq + 1 }

            else
                model2

        effects =
            List.map fromPacingEffect outcome.effects
                ++ (if outcome.hostSync then
                        [ Broadcast ]

                    else
                        []
                   )
    in
    ( model3, effects )



-- HELPERS


seatIsCpu : Match -> Int -> Bool
seatIsCpu m i =
    Match.seats m
        |> List.drop i
        |> List.head
        |> Maybe.map .cpu
        |> Maybe.withDefault True


pushLog : String -> List String -> List String
pushLog line log =
    List.take 30 (line :: log)




-- VIEW


view : ViewConfig msg -> Model -> Html msg
view cfg model =
    let
        state =
            Felt.fromMatch
                { match = model.match
                , tLeft = model.tLeft
                , afkLeft = model.afkLeft
                , slapId = model.slapId
                , log = model.log
                , paused = model.paused
                , menuOpen = model.menuOpen
                , swapSel = model.swapSel
                , fxOverlay = model.fxOverlay
                , autoForSeat = cfg.autoForSeat
                }
    in
    Felt.view (feltConfig cfg state.me) state


feltConfig : ViewConfig msg -> Int -> Felt.Config msg
feltConfig cfg me =
    { onTap = cfg.toMsg HumanTap
    , onPauseMenu = cfg.toMsg (PauseMenu { pauseSeat = me })
    , onResume = cfg.toMsg (Resume False)
    , onDismissMenu = cfg.toMsg (PauseMenu { pauseSeat = me })
    , onRequestPause = cfg.toMsg (PauseMenu { pauseSeat = me })
    , onLeave = cfg.leaveTable
    , onPickTarget = \i -> cfg.toMsg (PickTarget i)
    , onPlayDrawn = \i -> cfg.toMsg (PlayDrawnCard i)
    , onSwapToggle = \i -> cfg.toMsg (SwapToggle i)
    , onSwapFinish = cfg.toMsg SwapFinish
    , setSpeed = cfg.setSpeed
    , setAuto = cfg.setAuto
    , settings = cfg.settings
    , motion = cfg.motion
    , motionMsg = cfg.motionMsg
    , reducedMotion = cfg.reducedMotion
    }
