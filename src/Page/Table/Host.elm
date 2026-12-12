module Page.Table.Host exposing
    ( Config
    , Deal
    , Effect(..)
    , Model
    , Msg(..)
    , ViewConfig
    , begin
    , effectsToCmd
    , emptyModel
    , rematch
    , step
    , subscriptions
    , update
    , view
    , withMatch
    )

{-| Host Table page TEA: nested Pacing + host chrome + protocol + online session.
Pure play loop is `begin`/`rematch`/`step` + Effect (test seam); `update` maps Effect → Cmd (incl. Broadcast).
-}

import Anim.Engine.Transition as Transition
import Browser.Dom as Dom
import Copy
import Domain.Deal as Deal
import Domain.Match as Match exposing (Match)
import Domain.Match.Types as MatchTypes exposing (Answer(..))
import Fx.Overlay as Overlay
import Html exposing (Html)
import Online.Connection as Conn
import Online.FxWire as FxWire
import Online.HostRules as Host
import Online.Presence as OnlinePresence
import Online.Protocol as Protocol
import Online.Snapshot as Snapshot
import Page.Table.Felt as Felt
import Page.Table.Pacing as Pacing
import Ports
import Process
import Settings exposing (Settings, Speed)
import Task
import Time
import Ui.Dialog as Dialog


type alias Model =
    { pacing : Pacing.State
    , seed : Int
    , waitSeq : Int
    , fxq : List Protocol.FxEvent
    , pauseSeat : Int
    , episode : String
    , seq : Int
    , bindings : List Host.Binding
    , cpuFill : Int
    , lastSent : Float
    , presence : OnlinePresence.Presence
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
    | Answer Answer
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
    = Pace Pacing.Effect
    | Broadcast


emptyModel : Model
emptyModel =
    withMatch (Match.deal { names = [ "A", "B" ], dealer = 0, deck = Match.buildDeck })


withMatch : Match -> Model
withMatch m =
    { pacing = Pacing.fromMatch m
    , seed = 1
    , waitSeq = 0
    , fxq = []
    , pauseSeat = -1
    , episode = ""
    , seq = 0
    , bindings = []
    , cpuFill = 0
    , lastSent = 0
    , presence = OnlinePresence.idle
    }



-- BEGIN / REMATCH


begin : Config -> Deal -> OnlinePresence.Presence -> List Host.Binding -> Int -> ( Model, List Effect )
begin _ deal presence bindings cpuFill =
    dealMatch deal presence bindings cpuFill


rematch : Config -> Deal -> OnlinePresence.Presence -> List Host.Binding -> Int -> Model -> ( Model, List Effect )
rematch _ deal presence bindings cpuFill _ =
    dealMatch deal presence bindings cpuFill


dealMatch : Deal -> OnlinePresence.Presence -> List Host.Binding -> Int -> ( Model, List Effect )
dealMatch deal presence bindings cpuFill =
    let
        plans =
            deal.plans

        n =
            List.length plans

        seed1 =
            modBy 2147483647 (deal.seed * 1103515245 + 12345)

        deck =
            Deal.shuffleDeck seed1 Match.buildDeck

        dealer =
            modBy (max 1 n) seed1

        m0 =
            Deal.startMatch
                { names = List.map .name plans
                , cpus = List.map .cpu plans
                , dealer = dealer
                , deck = deck
                , minSeconds = deal.minSeconds
                }

        episode =
            "e" ++ String.fromInt seed1

        dealerName =
            Copy.seatName m0 dealer

        nextName =
            Copy.seatName m0 (Match.nextSeat m0)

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

        pacing =
            let
                base =
                    Pacing.fromMatch m0
            in
            { base
                | scheduleId = sid
                , scheduleLeft = Just 900
                , fxGen = deal.fxGen
                , log = logs
            }

        model =
            { pacing = pacing
            , seed = seed1
            , waitSeq = 0
            , fxq = []
            , pauseSeat = -1
            , episode = episode
            , seq = 0
            , bindings = bindings
            , cpuFill = cpuFill
            , lastSent = 0
            , presence = presence
            }
    in
    ( model, [ Pace (Pacing.Schedule sid 900), Broadcast ] )



-- UPDATE


step : Msg -> Config -> Model -> ( Model, List Effect )
step msg cfg model =
    case msg of
        Scheduled sid ->
            if sid /= model.pacing.scheduleId then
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
            resumePlay auto cfg (mapPacing (\p -> { p | menuOpen = False }) model)

        ClearFx gen ->
            if gen /= model.pacing.fxGen then
                ( model, [] )

            else
                ( mapPacing (\p -> { p | fxOverlay = Overlay.emptyOverlay }) model, [] )

        AutoKick ->
            autoKick cfg model

        Pause { pauseSeat } ->
            pauseNow pauseSeat model

        PauseMenu { pauseSeat } ->
            let
                ( model1, effects ) =
                    if model.pacing.paused then
                        ( mapPacing (\p -> { p | menuOpen = True }) model
                        , [ Pace (Pacing.Focus (Dialog.dialogSpec "pause-title").focusId) ]
                        )

                    else
                        let
                            ( m2, fx ) =
                                pauseNow pauseSeat model
                        in
                        ( mapPacing (\p -> { p | menuOpen = True }) m2
                        , Pace (Pacing.Focus (Dialog.dialogSpec "pause-title").focusId) :: fx
                        )
            in
            ( model1, effects )

        Commit next reschedule ->
            afterMatch cfg model next reschedule

        SwapToggle j ->
            swapToggle j cfg model

        SwapFinish ->
            applyAnswer Done cfg (mapPacing (\p -> { p | swapSel = Nothing }) model)

        PickTarget idx ->
            applyAnswer (PickFromTarget idx) cfg model

        PlayDrawnCard idx ->
            applyAnswer (PlayDrawn idx) cfg model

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
            ( model, Ports.peerCmd OnlinePresence.encodeLeaveAfterClosed )

        _ ->
            let
                ( model1, effects ) =
                    step msg cfg model

                model2 =
                    { model1 | pacing = Pacing.armSchedule (pacingEffects effects) model1.pacing }
            in
            effectsToCmd cfg model2 effects


effectsToCmd : Config -> Model -> List Effect -> ( Model, Cmd Msg )
effectsToCmd cfg model effects =
    let
        foldEffect e ( mAcc, cmds ) =
            case e of
                Pace (Pacing.Schedule sid ms) ->
                    ( mAcc
                    , (Process.sleep (toFloat ms) |> Task.perform (\_ -> Scheduled sid)) :: cmds
                    )

                Pace (Pacing.Media vals) ->
                    ( mAcc, Cmd.batch (List.map Ports.mediaCmd vals) :: cmds )

                Pace (Pacing.Focus id) ->
                    ( mAcc, Task.attempt (\_ -> FocusNoOp) (Dom.focus id) :: cmds )

                Pace (Pacing.SleepClearFx gen ms) ->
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
        p =
            model.pacing

        ( snap, seq1 ) =
            Snapshot.makeSnapshot
                { match = p.match
                , bindings = model.bindings
                , episode = model.episode
                , seq = model.seq
                , tk = Settings.speedToString cfg.settings.tk
                , tLeft = p.tLeft
                , paused = p.paused
                , pauseSeat = model.pauseSeat
                , modal = p.menuOpen || Match.isPrompting p.match
                , log = p.log
                , afkLeft = p.afkLeft
                , waitSeq = model.waitSeq
                , fx = model.fxq
                , go =
                    if Match.isOver p.match then
                        Just
                            { w = Maybe.withDefault "Nessuno" p.winnerName
                            , rank = List.map .name (Match.seats p.match)
                            , st = ""
                            }

                    else
                        Nothing
                }
    in
    ( { model | seq = seq1, fxq = [] }
    , Cmd.batch
        [ Ports.peerCmd (Host.encodeEmitSt snap)
        , Task.perform (\pNow -> MarkSent (toFloat (Time.posixToMillis pNow))) Time.now
        ]
    )


subscriptions : Model -> Sub Msg
subscriptions _ =
    Pacing.subscriptions Clock


swapToggle : Int -> Config -> Model -> ( Model, List Effect )
swapToggle j cfg model =
    case model.pacing.swapSel of
        Nothing ->
            ( mapPacing (\p -> { p | swapSel = Just j }) model, [] )

        Just a ->
            if a == j then
                ( mapPacing (\p -> { p | swapSel = Nothing }) model, [] )

            else
                applyAnswer (SwapSeats a j) cfg (mapPacing (\p -> { p | swapSel = Nothing }) model)



-- SCHEDULE / AFTER


autoKick : Config -> Model -> ( Model, List Effect )
autoKick cfg model =
    let
        m =
            model.pacing.match

        promptI =
            Maybe.withDefault -1 (Match.promptSeat m)
    in
    if Match.isPrompting m && not (Match.seatIsCpu m promptI) && cfg.autoForSeat promptI then
        afterMatch cfg model (Match.autoResolve m) True

    else if Match.isWaiting m && cfg.autoForSeat (Match.nextSeat m) then
        afterMatch cfg model (Match.apply MatchTypes.Step m) True

    else
        ( model, [] )


runSchedule : Config -> Model -> ( Model, List Effect )
runSchedule cfg model =
    applyOutcome model (Pacing.runSchedule (pacingCfg cfg) model.pacing)


afterMatch : Config -> Model -> Match -> Bool -> ( Model, List Effect )
afterMatch cfg prevModel m reschedule =
    applyOutcome prevModel (Pacing.afterMatch (pacingCfg cfg) prevModel.pacing m reschedule)


humanTap : Config -> Model -> ( Model, List Effect )
humanTap cfg model =
    let
        p =
            model.pacing
    in
    if p.paused || p.menuOpen || Match.isOver p.match || not (Match.isWaiting p.match) then
        ( model, [] )

    else
        afterMatch cfg model (Match.apply MatchTypes.Step p.match) True


applyAnswer : Answer -> Config -> Model -> ( Model, List Effect )
applyAnswer ans cfg model =
    let
        p =
            model.pacing
    in
    if p.paused || Match.isOver p.match then
        ( model, [] )

    else
        afterMatch cfg model (Match.apply (MatchTypes.Answer ans) p.match) True


pauseNow : Int -> Model -> ( Model, List Effect )
pauseNow pauseSeat model =
    let
        p =
            model.pacing
    in
    if p.paused || Match.isOver p.match then
        ( model, [] )

    else
        ( { model
            | pacing =
                { p
                    | paused = True
                    , afkLeft = Just (toFloat Match.afkMs)
                    , log = Copy.pushLog "Pausa (max 10 secondi)." p.log
                }
            , pauseSeat = pauseSeat
          }
        , [ Broadcast ]
        )


resumePlay : Bool -> Config -> Model -> ( Model, List Effect )
resumePlay auto cfg model =
    let
        cleared =
            if model.pacing.paused then
                { model | pauseSeat = -1 }

            else
                model
    in
    applyOutcome cleared (Pacing.resumePlay auto (pacingCfg cfg) cleared.pacing)


tickClock : Float -> Config -> Model -> ( Model, List Effect )
tickClock dtMs cfg model =
    applyOutcome model (Pacing.tickClock dtMs (pacingCfg cfg) model.pacing)


pacingCfg : Config -> Pacing.Config
pacingCfg cfg =
    { settings = cfg.settings
    , autoForSeat = cfg.autoForSeat
    }


pacingEffects : List Effect -> List Pacing.Effect
pacingEffects effects =
    List.filterMap
        (\e ->
            case e of
                Pace pe ->
                    Just pe

                Broadcast ->
                    Nothing
        )
        effects


applyOutcome : Model -> Pacing.Outcome -> ( Model, List Effect )
applyOutcome model outcome =
    let
        model1 =
            { model | pacing = outcome.state }

        model2 =
            if List.isEmpty outcome.gated then
                model1

            else
                { model1 | fxq = model1.fxq ++ FxWire.fromLocal outcome.gated }

        model3 =
            if outcome.beganWait then
                { model2 | waitSeq = model2.seq + 1 }

            else
                model2

        effects =
            List.map Pace outcome.effects
                ++ (if outcome.hostSync then
                        [ Broadcast ]

                    else
                        []
                   )
    in
    ( model3, effects )


mapPacing : (Pacing.State -> Pacing.State) -> Model -> Model
mapPacing f model =
    { model | pacing = f model.pacing }



-- VIEW


view : ViewConfig msg -> Model -> Html msg
view cfg model =
    let
        p =
            model.pacing

        state =
            Felt.fromMatch
                { match = p.match
                , tLeft = p.tLeft
                , afkLeft = p.afkLeft
                , slapId = p.slapId
                , log = p.log
                , paused = p.paused
                , menuOpen = p.menuOpen
                , swapSel = p.swapSel
                , fxOverlay = p.fxOverlay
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
