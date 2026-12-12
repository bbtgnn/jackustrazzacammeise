module Page.Table.AuthoritativePlay exposing
    ( Msg(..)
    , step
    )

{-| Authoritative Local/Host play loop: Msg → Pacing.Outcome.

Local and Host stay thin adapters; Host alone maps Outcome → Broadcast / fxq / waitSeq.

-}

import Domain.Match as Match exposing (Match)
import Domain.Match.Types as MatchTypes exposing (Answer(..))
import Page.Table.Pacing as Pacing exposing (Outcome)



-- MSG


type Msg
    = HumanTap
    | Answer Answer
    | AutoKick
    | Commit Match Bool
    | RunSchedule
    | Tick Float
    | Resume Bool
    | SwapToggle Int



-- STEP


step : Msg -> Pacing.Config -> Pacing.State -> Outcome
step msg cfg state =
    case msg of
        HumanTap ->
            humanTap cfg state

        Answer ans ->
            applyAnswer ans cfg state

        AutoKick ->
            autoKick cfg state

        Commit next reschedule ->
            Pacing.afterMatch cfg state next reschedule

        RunSchedule ->
            Pacing.runSchedule cfg state

        Tick dt ->
            Pacing.tickClock dt cfg state

        Resume auto ->
            Pacing.resumePlay auto cfg state

        SwapToggle j ->
            swapToggle j cfg state



-- PLAY POLICY


humanTap : Pacing.Config -> Pacing.State -> Outcome
humanTap cfg state =
    if state.paused || state.menuOpen || Match.isOver state.match || not (Match.isWaiting state.match) then
        idle state

    else
        Pacing.afterMatch cfg state (Match.apply MatchTypes.Step state.match) True


applyAnswer : Answer -> Pacing.Config -> Pacing.State -> Outcome
applyAnswer ans cfg state =
    if state.paused || Match.isOver state.match then
        idle state

    else
        Pacing.afterMatch cfg state (Match.apply (MatchTypes.Answer ans) state.match) True


autoKick : Pacing.Config -> Pacing.State -> Outcome
autoKick cfg state =
    let
        m =
            state.match

        promptI =
            Maybe.withDefault -1 (Match.promptSeat m)
    in
    if Match.isPrompting m && not (Match.seatIsCpu m promptI) && cfg.autoForSeat promptI then
        Pacing.afterMatch cfg state (Match.autoResolve m) True

    else if Match.isWaiting m && cfg.autoForSeat (Match.nextSeat m) then
        Pacing.afterMatch cfg state (Match.apply MatchTypes.Step m) True

    else
        idle state


swapToggle : Int -> Pacing.Config -> Pacing.State -> Outcome
swapToggle j cfg state =
    case state.swapSel of
        Nothing ->
            idle { state | swapSel = Just j }

        Just a ->
            if a == j then
                idle { state | swapSel = Nothing }

            else
                applyAnswer (SwapSeats a j) cfg { state | swapSel = Nothing }


idle : Pacing.State -> Outcome
idle state =
    { state = state
    , effects = []
    , gated = []
    , beganWait = False
    , hostSync = False
    }
