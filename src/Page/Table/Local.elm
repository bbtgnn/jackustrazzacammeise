module Page.Table.Local exposing
    ( Config
    , Effect(..)
    , Model
    , Msg(..)
    , ViewConfig
    , begin
    , effectsToCmd
    , emptyModel
    , match
    , step
    , subscriptions
    , update
    , view
    , withMatch
    )

{-| Local Table page TEA: Match + local chrome.
Pure play loop is `begin`/`step` + Effect (test seam); `update`/`effectsToCmd` map Effect → Cmd.
-}

import Anim.Engine.Transition as Transition
import Browser.Dom as Dom
import Domain.Match as Match exposing (Match)
import Html exposing (Html)
import Json.Encode as Encode
import Local.Fx as Fx
import Local.Session as Session
import Local.Settings as Settings exposing (Settings, Speed(..))
import Local.Ui as Ui
import Page.Table.Felt as Felt
import Page.Table.Pacing as Pacing
import Ports
import Process
import Task



-- MODEL


type alias Model =
    { match : Match
    , paused : Bool
    , menuOpen : Bool
    , tLeft : Float
    , scheduleId : Int
    , scheduleLeft : Maybe Float
    , afkLeft : Maybe Float
    , swapSel : Maybe Int
    , winnerName : Maybe String
    , fxOverlay : Fx.Overlay
    , fxGen : Int
    , slapId : Maybe Int
    , log : List String
    , seed : Int
    }


type alias Config =
    { settings : Settings
    , autoForSeat : Int -> Bool
    }


type alias ViewConfig msg =
    { toMsg : Msg -> msg
    , setSpeed : Speed -> msg
    , setAuto : Bool -> msg
    , quitToSetup : msg
    , motionMsg : Transition.AnimMsg -> msg
    , settings : Settings
    , motion : Transition.AnimState
    , reducedMotion : Bool
    , autoForSeat : Int -> Bool
    }


match : Model -> Match
match model =
    model.match


{-| Wrap a Match in default local chrome (tests / Screen fixtures).
-}
withMatch : Match -> Model
withMatch m =
    { match = m
    , paused = False
    , menuOpen = False
    , tLeft = toFloat (Match.timerSet m)
    , scheduleId = 0
    , scheduleLeft = Nothing
    , afkLeft = Nothing
    , swapSel = Nothing
    , winnerName = Nothing
    , fxOverlay = Fx.emptyOverlay
    , fxGen = 0
    , slapId = Nothing
    , log = []
    , seed = 1
    }


emptyModel : Model
emptyModel =
    withMatch (Match.deal { names = [ "A", "B" ], dealer = 0, deck = Match.buildDeck })



-- MSG / EFFECT


type Msg
    = Scheduled Int
    | Clock Float
    | HumanTap
    | Answer Match.Answer
    | Resume Bool
    | ClearFx Int
    | AutoKick
    | PauseMenu
    | SwapToggle Int
    | SwapFinish
    | PickTarget Int
    | PlayDrawnCard Int
    | FocusNoOp


type Effect
    = Schedule Int Int
    | Media (List Encode.Value)
    | Focus String
    | SleepClearFx Int Int



-- BEGIN / STEP (test seam)


begin : Config -> Int -> ( Model, List Effect )
begin cfg seed =
    let
        players =
            cfg.settings.players

        n =
            List.length players

        seed1 =
            modBy 2147483647 (seed * 1103515245 + 12345)

        deck =
            Session.shuffleDeck seed1 Match.buildDeck

        dealer =
            modBy n seed1

        names =
            List.indexedMap
                (\i p ->
                    let
                        trimmed =
                            String.trim p.name
                    in
                    if trimmed == "" then
                        "Giocatore " ++ String.fromInt (i + 1)

                    else
                        trimmed
                )
                players

        m0 =
            Session.startMatch
                { names = names
                , cpus = List.map .cpu players
                , dealer = dealer
                , deck = deck
                , minSeconds = cfg.settings.min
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
            1

        model =
            { match = m0
            , paused = False
            , menuOpen = False
            , tLeft = toFloat (Match.timerSet m0)
            , scheduleId = sid
            , scheduleLeft = Just 900
            , afkLeft = Nothing
            , swapSel = Nothing
            , winnerName = Nothing
            , fxOverlay = Fx.emptyOverlay
            , fxGen = 0
            , slapId = Nothing
            , log = logs
            , seed = seed1
            }
    in
    ( model, [ Schedule sid 900 ] )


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
            resumePlay auto cfg model

        ClearFx gen ->
            if gen /= model.fxGen then
                ( model, [] )

            else
                ( { model | fxOverlay = Fx.emptyOverlay }, [] )

        AutoKick ->
            autoKick cfg model

        PauseMenu ->
            pauseMenu model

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



-- UPDATE (public TEA)


update : Msg -> Config -> Model -> ( Model, Cmd Msg )
update msg cfg model =
    let
        ( model1, effects ) =
            step msg cfg model

        -- Arm schedule on the animation-frame clock (same lifeline as tLeft).
        -- Process.sleep is heavily throttled in unfocused tabs while rAF may still
        -- run, which froze Match after Tempo scaduto under browser automation.
        model2 =
            applyState (Pacing.armSchedule (toPacingEffects effects) (toState model1)) model1
    in
    ( model2, effectsToCmd effects )


effectsToCmd : List Effect -> Cmd Msg
effectsToCmd effects =
    effects
        |> List.map
            (\e ->
                case e of
                    Schedule sid ms ->
                        -- Belt-and-suspenders with scheduleLeft+Clock: some hosts
                        -- throttle Time.every, others throttle Process.sleep / rAF.
                        Process.sleep (toFloat ms)
                            |> Task.perform (\_ -> Scheduled sid)

                    Media vals ->
                        vals
                            |> List.map Ports.mediaCmd
                            |> Cmd.batch

                    Focus id ->
                        Task.attempt (\_ -> FocusNoOp) (Dom.focus id)

                    SleepClearFx gen ms ->
                        Process.sleep (toFloat ms)
                            |> Task.perform (\_ -> ClearFx gen)
            )
        |> Cmd.batch


subscriptions : Model -> Sub Msg
subscriptions _ =
    Pacing.subscriptions Clock



-- CHROME MSGS


pauseMenu : Model -> ( Model, List Effect )
pauseMenu model =
    if Match.isOver model.match then
        ( model, [] )

    else if model.paused then
        ( { model | menuOpen = True }
        , [ Focus (Ui.dialogSpec "pause-title").focusId ]
        )

    else
        ( { model
            | paused = True
            , menuOpen = True
            , afkLeft = Just (toFloat Match.afkMs)
            , log = pushLog "Pausa (max 10 secondi)." model.log
          }
        , [ Focus (Ui.dialogSpec "pause-title").focusId ]
        )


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
    let
        m =
            model.match
    in
    if model.paused || model.menuOpen || Match.isOver m || not (Match.isWaiting m) then
        ( model, [] )

    else
        afterMatch cfg model (Match.apply Match.Step { m | waiting = False }) True


applyAnswer : Match.Answer -> Config -> Model -> ( Model, List Effect )
applyAnswer ans cfg model =
    if model.paused || Match.isOver model.match then
        ( model, [] )

    else
        afterMatch cfg model (Match.apply (Match.Answer ans) model.match) True


resumePlay : Bool -> Config -> Model -> ( Model, List Effect )
resumePlay auto cfg model =
    let
        ( model1, effects ) =
            applyOutcome model (Pacing.resumePlay auto (pacingCfg cfg) (toState model))

        focusRestore =
            if model.paused && not model1.paused then
                [ Focus Ui.pauseFocusRestore ]

            else
                []
    in
    ( model1, focusRestore ++ effects )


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


toPacingEffects : List Effect -> List Pacing.Effect
toPacingEffects effects =
    List.map
        (\e ->
            case e of
                Schedule sid ms ->
                    Pacing.Schedule sid ms

                Media vals ->
                    Pacing.Media vals

                Focus id ->
                    Pacing.Focus id

                SleepClearFx gen ms ->
                    Pacing.SleepClearFx gen ms
        )
        effects


fromPacingEffects : List Pacing.Effect -> List Effect
fromPacingEffects effects =
    List.map
        (\e ->
            case e of
                Pacing.Schedule sid ms ->
                    Schedule sid ms

                Pacing.Media vals ->
                    Media vals

                Pacing.Focus id ->
                    Focus id

                Pacing.SleepClearFx gen ms ->
                    SleepClearFx gen ms
        )
        effects


applyOutcome : Model -> Pacing.Outcome -> ( Model, List Effect )
applyOutcome model outcome =
    ( applyState outcome.state model, fromPacingEffects outcome.effects )



-- VIEW


view : ViewConfig msg -> Model -> Html msg
view cfg model =
    Felt.view (feltConfig cfg)
        (Felt.fromMatch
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
        )


feltConfig : ViewConfig msg -> Felt.Config msg
feltConfig cfg =
    { onTap = cfg.toMsg HumanTap
    , onPauseMenu = cfg.toMsg PauseMenu
    , onResume = cfg.toMsg (Resume False)
    , onDismissMenu = cfg.toMsg PauseMenu
    , onRequestPause = cfg.toMsg PauseMenu
    , onLeave = cfg.quitToSetup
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


