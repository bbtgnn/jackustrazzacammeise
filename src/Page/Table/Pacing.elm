module Page.Table.Pacing exposing
    ( Config
    , Effect(..)
    , Outcome
    , State
    , afterMatch
    , armSchedule
    , runSchedule
    , resumePlay
    , subscriptions
    , tickClock
    )

{-| Shared Match Table pacing: schedule / AFK / timer + MatchClock arming.

Local and Host are thin adapters; Host maps Outcome → Broadcast / fxq / waitSeq.
-}

import Browser.Events
import Domain.Match as Match exposing (Match, Prompt(..))
import Json.Encode as Encode
import Local.Fx as Fx
import Local.Session as Session
import Local.Settings exposing (Settings, Speed(..))
import Local.Ui as Ui
import Time



-- TYPES


type alias Config =
    { settings : Settings
    , autoForSeat : Int -> Bool
    }


{-| Shared pacing fields. Adapters embed these on their Model.
-}
type alias State =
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
    }


type Effect
    = Schedule Int Int
    | Media (List Encode.Value)
    | Focus String
    | SleepClearFx Int Int


{-| Result of a pacing step. Host uses gated/beganWait/hostSync; Local ignores them.
-}
type alias Outcome =
    { state : State
    , effects : List Effect
    , gated : List Fx.Fx
    , beganWait : Bool
    , hostSync : Bool
    }


idle : State -> Outcome
idle state =
    { state = state
    , effects = []
    , gated = []
    , beganWait = False
    , hostSync = False
    }


withEffects : State -> List Effect -> Outcome
withEffects state effects =
    { state = state
    , effects = effects
    , gated = []
    , beganWait = False
    , hostSync = False
    }



-- CLOCK (internal MatchClock seam)


armSchedule : List Effect -> State -> State
armSchedule effects state =
    List.foldl
        (\e s ->
            case e of
                Schedule sid ms ->
                    if sid == s.scheduleId then
                        { s | scheduleLeft = Just (toFloat ms) }

                    else
                        s

                _ ->
                    s
        )
        state
        effects


subscriptions : (Float -> msg) -> Sub msg
subscriptions toClock =
    -- rAF + interval: CursorBrowser / background tabs often starve one or the other.
    Sub.batch
        [ Browser.Events.onAnimationFrameDelta toClock
        , Time.every 100 (\_ -> toClock 100)
        ]



-- AFTER / SCHEDULE


afterMatch : Config -> State -> Match -> Bool -> Outcome
afterMatch cfg prevState m reschedule =
    let
        prev =
            prevState.match

        over =
            Match.isOver m

        winnerName =
            Match.winner m
                |> Maybe.map (Session.seatName m)

        sid =
            prevState.scheduleId + 1

        events =
            Fx.diff prev m

        gated =
            Fx.gateSound cfg.settings.sound events

        hold =
            Fx.scheduleHold cfg.settings.tk events

        delay =
            Session.delayMs cfg.settings.speed (Match.phase m) + hold

        overlay =
            Fx.overlayFrom events

        gen =
            if hasOverlayVisual overlay then
                prevState.fxGen + 1

            else
                prevState.fxGen

        clearMs =
            overlayClearMs cfg.settings.tk overlay

        hadPrompt =
            Match.prompt prev /= Nothing

        promptGone =
            hadPrompt && Match.prompt m == Nothing

        schedEffects =
            if over || not reschedule || prevState.paused then
                []

            else
                [ Schedule sid delay ]

        focusEffects =
            if promptGone && not over then
                [ Focus Ui.promptFocusRestore ]

            else
                []

        media =
            Fx.mediaCmds gated

        mediaEffects =
            if List.isEmpty media then
                []

            else
                [ Media media ]

        clearEffects =
            if hasOverlayVisual overlay then
                [ SleepClearFx gen clearMs ]

            else
                []

        nextOverlay =
            mergeFxOverlay overlay prevState.fxOverlay

        state1 =
            { prevState
                | match = m
                , winnerName = winnerName
                , scheduleId = sid
                , scheduleLeft =
                    if over || not reschedule || prevState.paused then
                        Nothing

                    else
                        prevState.scheduleLeft
                , afkLeft = Nothing
                , swapSel =
                    if Match.prompt m == Nothing then
                        Nothing

                    else
                        prevState.swapSel
                , fxOverlay = nextOverlay
                , fxGen = gen
                , slapId = Fx.slapCardId (Just prev) m
            }
    in
    { state = state1
    , effects = schedEffects ++ focusEffects ++ mediaEffects ++ clearEffects
    , gated = gated
    , beganWait = False
    , hostSync = True
    }


runSchedule : Config -> State -> Outcome
runSchedule cfg state =
    let
        m =
            state.match
    in
    if not (Session.canSchedule state.paused (Match.isOver m)) || state.menuOpen then
        idle state

    else if Match.prompt m /= Nothing then
        let
            seat =
                Maybe.withDefault -1 (Session.promptSeat m)
        in
        if seatIsCpu m seat || cfg.autoForSeat seat then
            afterMatch cfg state (Match.autoStep m) True

        else
            { state = { state | afkLeft = Just (toFloat Match.afkMs) }
            , effects = [ Focus (promptFocusId (Match.prompt m)) ]
            , gated = []
            , beganWait = False
            , hostSync = False
            }

    else if Session.needsHumanTap (cfg.autoForSeat (Match.nextSeat m)) m then
        { state =
            { state
                | match = Match.beginWait m
                , afkLeft = Just (toFloat Match.afkMs)
            }
        , effects = []
        , gated = []
        , beganWait = True
        , hostSync = True
        }

    else
        afterMatch cfg state (Match.apply Match.Step m) True


resumePlay : Bool -> Config -> State -> Outcome
resumePlay auto cfg state =
    if not state.paused then
        idle state

    else
        let
            base =
                { state | paused = False, menuOpen = False, afkLeft = Nothing }

            sid =
                state.scheduleId + 1

            m =
                state.match
        in
        if auto then
            if Match.isWaiting m then
                afterMatch cfg
                    { base | log = pushLog "Pausa finita: si riparte." state.log, scheduleId = sid }
                    (Match.apply Match.Step { m | waiting = False })
                    True

            else if Match.prompt m /= Nothing then
                afterMatch cfg
                    { base | log = pushLog "Pausa finita: si riparte." state.log, scheduleId = sid }
                    (Match.autoStep m)
                    True

            else
                { state = { base | scheduleId = sid, log = pushLog "Pausa finita: si riparte." state.log }
                , effects = [ Schedule sid 300 ]
                , gated = []
                , beganWait = False
                , hostSync = True
                }

        else
            { state = { base | scheduleId = sid }
            , effects = [ Schedule sid 300 ]
            , gated = []
            , beganWait = False
            , hostSync = True
            }


tickClock : Float -> Config -> State -> Outcome
tickClock dtMs cfg state =
    let
        m =
            state.match
    in
    if Match.isOver m then
        idle { state | scheduleLeft = Nothing }

    else if state.paused then
        case state.afkLeft of
            Just left ->
                let
                    left1 =
                        left - dtMs
                in
                if left1 <= 0 then
                    resumePlay True cfg state

                else
                    idle { state | afkLeft = Just left1 }

            Nothing ->
                idle state

    else
        case state.scheduleLeft of
            Just left ->
                let
                    left1 =
                        left - dtMs
                in
                if left1 <= 0 then
                    runSchedule cfg { state | scheduleLeft = Nothing }

                else
                    tickClockBody dtMs cfg { state | scheduleLeft = Just left1 }

            Nothing ->
                tickClockBody dtMs cfg state


tickClockBody : Float -> Config -> State -> Outcome
tickClockBody dtMs cfg state =
    let
        m =
            state.match
    in
    case state.afkLeft of
        Just left ->
            let
                left1 =
                    left - dtMs
            in
            if left1 <= 0 then
                if Match.isWaiting m then
                    afterMatch cfg
                        { state
                            | log =
                                pushLog
                                    (Session.afkWaitLog (Session.seatName m (Match.nextSeat m)))
                                    state.log
                        }
                        (Match.apply Match.ExpireAfk m)
                        True

                else if Match.prompt m /= Nothing then
                    let
                        nm =
                            Session.promptSeat m
                                |> Maybe.map (Session.seatName m)
                                |> Maybe.withDefault "Qualcuno"
                    in
                    afterMatch cfg
                        { state | log = pushLog (Session.afkPromptLog nm) state.log }
                        (Match.apply Match.ExpireAfk m)
                        True

                else
                    idle { state | afkLeft = Nothing }

            else
                idle { state | afkLeft = Just left1 }

        Nothing ->
            if Match.timerExpired m || Match.phase m /= Match.Play || state.menuOpen then
                idle state

            else
                let
                    t1 =
                        state.tLeft - dtMs / 1000
                in
                if t1 <= 0 then
                    afterMatch cfg
                        { state | tLeft = 0, log = pushLog "Tempo scaduto!" state.log }
                        (Match.apply Match.ExpireTimer m)
                        True

                else
                    idle { state | tLeft = t1 }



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


promptFocusId : Maybe Prompt -> String
promptFocusId prompt =
    case prompt of
        Just (Swap _) ->
            (Ui.dialogSpec "prompt-swap-title").focusId

        _ ->
            (Ui.dialogSpec "prompt-rg-title").focusId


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
