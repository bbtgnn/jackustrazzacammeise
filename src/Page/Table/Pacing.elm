module Page.Table.Pacing exposing
    ( Config
    , Effect(..)
    , Outcome
    , State
    , afterMatch
    , armSchedule
    , canSchedule
    , delayMs
    , fromMatch
    , needsHumanTap
    , resumePlay
    , runSchedule
    , subscriptions
    , tickClock
    )

{-| Shared Match Table pacing: schedule / AFK / timer + MatchClock arming.

Play intents (tap/answer/autoKick) live in `Page.Table.AuthoritativePlay`.
Local/Host adapt Outcome; Host maps Outcome → Broadcast / fxq / waitSeq.

-}

import Browser.Events
import Copy
import Domain.Match as Match exposing (Match)
import Domain.Match.Types exposing (Action(..), Mode(..), Phase(..), Prompt(..))
import Fx
import Fx.Media as Media
import Fx.Overlay as Overlay exposing (Overlay)
import Fx.Timing as Timing
import Json.Encode as Encode
import Settings exposing (Settings, Speed(..))
import Time
import Ui.Dialog as Dialog
import Ui.Focus as FocusIds



-- TYPES


type alias Config =
    { settings : Settings
    , autoForSeat : Int -> Bool
    }


{-| Shared pacing fields. Local/Host nest this as `pacing : State`.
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
    , fxOverlay : Overlay
    , fxGen : Int
    , slapId : Maybe Int
    , log : List String
    }


{-| Default chrome around a Match (tests / Screen fixtures / empty Host).
-}
fromMatch : Match -> State
fromMatch m =
    { match = m
    , paused = False
    , menuOpen = False
    , tLeft = toFloat (Match.timerSet m)
    , scheduleId = 0
    , scheduleLeft = Nothing
    , afkLeft = Nothing
    , swapSel = Nothing
    , winnerName = Nothing
    , fxOverlay = Overlay.emptyOverlay
    , fxGen = 0
    , slapId = Nothing
    , log = []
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
                |> Maybe.map (Copy.seatName m)

        sid =
            prevState.scheduleId + 1

        events =
            Fx.diff prev m

        gated =
            Media.gateSound cfg.settings.sound events

        hold =
            Timing.scheduleHold cfg.settings.tk events

        delay =
            delayMs cfg.settings.speed (Match.phase m) + hold

        overlay =
            Overlay.overlayFrom events

        gen =
            if Overlay.hasOverlayVisual overlay then
                prevState.fxGen + 1

            else
                prevState.fxGen

        clearMs =
            Overlay.overlayClearMs cfg.settings.tk overlay

        hadPrompt =
            Match.isPrompting prev

        promptGone =
            hadPrompt && not (Match.isPrompting m)

        schedEffects =
            if over || not reschedule || prevState.paused then
                []

            else
                [ Schedule sid delay ]

        focusEffects =
            if promptGone && not over then
                [ Focus FocusIds.promptFocusRestore ]

            else
                []

        media =
            Media.mediaCmds gated

        mediaEffects =
            if List.isEmpty media then
                []

            else
                [ Media media ]

        clearEffects =
            if Overlay.hasOverlayVisual overlay then
                [ SleepClearFx gen clearMs ]

            else
                []

        nextOverlay =
            Overlay.mergeFxOverlay overlay prevState.fxOverlay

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
                    if not (Match.isPrompting m) then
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
    if not (canSchedule state.paused (Match.isOver m)) || state.menuOpen then
        idle state

    else if Match.isPrompting m then
        let
            seat =
                Maybe.withDefault -1 (Match.promptSeat m)
        in
        if Match.seatIsCpu m seat || cfg.autoForSeat seat then
            afterMatch cfg state (Match.autoStep m) True

        else
            { state = { state | afkLeft = Just (toFloat Match.afkMs) }
            , effects = [ Focus (promptFocusId (Match.mode m)) ]
            , gated = []
            , beganWait = False
            , hostSync = False
            }

    else if needsHumanTap (cfg.autoForSeat (Match.nextSeat m)) m then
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
        afterMatch cfg state (Match.apply Step m) True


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
                    { base | log = Copy.pushLog "Pausa finita: si riparte." state.log, scheduleId = sid }
                    (Match.apply Step m)
                    True

            else if Match.isPrompting m then
                afterMatch cfg
                    { base | log = Copy.pushLog "Pausa finita: si riparte." state.log, scheduleId = sid }
                    (Match.autoStep m)
                    True

            else
                { state = { base | scheduleId = sid, log = Copy.pushLog "Pausa finita: si riparte." state.log }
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
                                Copy.pushLog
                                    (Copy.afkWaitLog (Copy.seatName m (Match.nextSeat m)))
                                    state.log
                        }
                        (Match.apply ExpireAfk m)
                        True

                else if Match.isPrompting m then
                    let
                        nm =
                            Match.promptSeat m
                                |> Maybe.map (Copy.seatName m)
                                |> Maybe.withDefault "Qualcuno"
                    in
                    afterMatch cfg
                        { state | log = Copy.pushLog (Copy.afkPromptLog nm) state.log }
                        (Match.apply ExpireAfk m)
                        True

                else
                    idle { state | afkLeft = Nothing }

            else
                idle { state | afkLeft = Just left1 }

        Nothing ->
            if Match.timerExpired m || not (Match.isPlaying m || Match.isPrompting m) || state.menuOpen then
                idle state

            else
                let
                    t1 =
                        state.tLeft - dtMs / 1000
                in
                if t1 <= 0 then
                    afterMatch cfg
                        { state | tLeft = 0, log = Copy.pushLog "Tempo scaduto!" state.log }
                        (Match.apply ExpireTimer m)
                        True

                else
                    idle { state | tLeft = t1 }



-- HELPERS / PACE GATES


{-| Oracle CPU pace bases (ms) on play phase; non-play uses ~45%.
-}
delayMs : Speed -> Phase -> Int
delayMs speed phase =
    let
        base =
            case speed of
                Slow ->
                    950

                Norm ->
                    560

                Fast ->
                    240
    in
    case phase of
        Play ->
            base

        _ ->
            floor (toFloat base * 0.45)


{-| Oracle `needsTap`: human (non-auto) on Play without pend / bare timer-expire.
-}
needsHumanTap : Bool -> Match -> Bool
needsHumanTap autoplay m =
    if Match.isOver m then
        False

    else if not (Match.isPlaying m) then
        False

    else if Match.pendOwner m /= Nothing then
        False

    else if Match.timerExpired m && Match.claim m == Nothing then
        False

    else
        let
            i =
                Match.nextSeat m

            seat =
                Match.seats m |> List.drop i |> List.head
        in
        case seat of
            Just s ->
                not s.cpu && not autoplay && s.alive

            Nothing ->
                False


canSchedule : Bool -> Bool -> Bool
canSchedule paused over =
    not paused && not over


promptFocusId : Mode -> String
promptFocusId mode =
    case mode of
        Prompting (Swap _) ->
            (Dialog.dialogSpec "prompt-swap-title").focusId

        _ ->
            (Dialog.dialogSpec "prompt-rg-title").focusId
