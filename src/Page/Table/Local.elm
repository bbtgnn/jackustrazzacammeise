module Page.Table.Local exposing
    ( Config
    , Effect
    , Model
    , Msg(..)
    , ViewConfig
    , begin
    , effectsToCmd
    , step
    , subscriptions
    , update
    , view
    , withMatch
    )

{-| Local Table page TEA: nested Pacing + local chrome.
Pure play loop is `begin`/`step` + Effect (test seam); `update`/`effectsToCmd` map Effect → Cmd.
-}

import Anim.Engine.Transition as Transition
import Browser.Dom as Dom
import Copy
import Domain.Deal as Deal
import Domain.Match as Match exposing (Match)
import Domain.Match.Types as MatchTypes exposing (Answer(..))
import Fx.Overlay as Overlay
import Html exposing (Html)
import Page.Table.Felt as Felt
import Page.Table.Pacing as Pacing exposing (Effect(..))
import Ports
import Process
import Settings exposing (Settings, Speed)
import Task
import Ui.Dialog as Dialog
import Ui.Focus as FocusIds



-- MODEL


type alias Model =
    { pacing : Pacing.State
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


{-| Wrap a Match in default local chrome (tests / Screen fixtures).
-}
withMatch : Match -> Model
withMatch m =
    { pacing = Pacing.fromMatch m
    , seed = 1
    }



-- MSG / EFFECT


type Msg
    = Scheduled Int
    | Clock Float
    | HumanTap
    | Answer Answer
    | Resume Bool
    | ClearFx Int
    | AutoKick
    | PauseMenu
    | SwapToggle Int
    | SwapFinish
    | PickTarget Int
    | PlayDrawnCard Int
    | FocusNoOp


type alias Effect =
    Pacing.Effect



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
            Deal.shuffleDeck seed1 Match.buildDeck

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
            Deal.startMatch
                { names = names
                , cpus = List.map .cpu players
                , dealer = dealer
                , deck = deck
                , minSeconds = cfg.settings.min
                }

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
            1

        pacing =
            let
                base =
                    Pacing.fromMatch m0
            in
            { base
                | scheduleId = sid
                , scheduleLeft = Just 900
                , log = logs
            }

        model =
            { pacing = pacing
            , seed = seed1
            }
    in
    ( model, [ Schedule sid 900 ] )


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
            resumePlay auto cfg model

        ClearFx gen ->
            if gen /= model.pacing.fxGen then
                ( model, [] )

            else
                ( mapPacing (\p -> { p | fxOverlay = Overlay.emptyOverlay }) model, [] )

        AutoKick ->
            autoKick cfg model

        PauseMenu ->
            pauseMenu model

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
            { model1 | pacing = Pacing.armSchedule effects model1.pacing }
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
    let
        p =
            model.pacing
    in
    if Match.isOver p.match then
        ( model, [] )

    else if p.paused then
        ( mapPacing (\x -> { x | menuOpen = True }) model
        , [ Focus (Dialog.dialogSpec "pause-title").focusId ]
        )

    else
        ( mapPacing
            (\x ->
                { x
                    | paused = True
                    , menuOpen = True
                    , afkLeft = Just (toFloat Match.afkMs)
                    , log = Copy.pushLog "Pausa (max 10 secondi)." x.log
                }
            )
            model
        , [ Focus (Dialog.dialogSpec "pause-title").focusId ]
        )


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

        m =
            p.match
    in
    if p.paused || p.menuOpen || Match.isOver m || not (Match.isWaiting m) then
        ( model, [] )

    else
        afterMatch cfg model (Match.apply MatchTypes.Step m) True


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


resumePlay : Bool -> Config -> Model -> ( Model, List Effect )
resumePlay auto cfg model =
    let
        ( model1, effects ) =
            applyOutcome model (Pacing.resumePlay auto (pacingCfg cfg) model.pacing)

        focusRestore =
            if model.pacing.paused && not model1.pacing.paused then
                [ Focus FocusIds.pauseFocusRestore ]

            else
                []
    in
    ( model1, focusRestore ++ effects )


tickClock : Float -> Config -> Model -> ( Model, List Effect )
tickClock dtMs cfg model =
    applyOutcome model (Pacing.tickClock dtMs (pacingCfg cfg) model.pacing)


pacingCfg : Config -> Pacing.Config
pacingCfg cfg =
    { settings = cfg.settings
    , autoForSeat = cfg.autoForSeat
    }


applyOutcome : Model -> Pacing.Outcome -> ( Model, List Effect )
applyOutcome model outcome =
    ( { model | pacing = outcome.state }, outcome.effects )


mapPacing : (Pacing.State -> Pacing.State) -> Model -> Model
mapPacing f model =
    { model | pacing = f model.pacing }



-- VIEW


view : ViewConfig msg -> Model -> Html msg
view cfg model =
    let
        p =
            model.pacing
    in
    Felt.view (feltConfig cfg)
        (Felt.fromMatch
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
