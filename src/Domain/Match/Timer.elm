module Domain.Match.Timer exposing
    ( startTimer
    , timerStep
    )

{-| Timer discard phase.
-}

import Domain.Match.Internal as Internal exposing (EngineMode(..), Match, TimerDiscard, TimerState)
import StateMachine exposing (State(..))


startTimer : Match -> Match
startTimer m =
    let
        s =
            case Internal.seatAt m.next m.seats of
                Just p ->
                    if p.alive then
                        m.next

                    else
                        Internal.nextAlive m.next m

                Nothing ->
                    m.next

        q =
            buildTimerQueue s m.discardX m
    in
    { m
        | mode = AtTimer (State { queue = q, first = s })
    }


buildTimerQueue : Int -> Int -> Match -> List TimerDiscard
buildTimerQueue start x m =
    let
        go j acc =
            let
                next =
                    { seat = j, left = x } :: acc

                j2 =
                    Internal.nextAlive j m
            in
            if j2 == start then
                List.reverse next

            else
                go j2 next
    in
    go start []


timerStep : TimerState -> Match -> Match
timerStep t m =
    case t.queue of
        [] ->
            finishTimer m t

        h :: rest ->
            let
                setTimer tState =
                    { m | mode = AtTimer (State tState) }
            in
            case Internal.seatAt h.seat m.seats of
                Just p ->
                    if p.alive && not (List.isEmpty p.deck) && h.left > 0 then
                        case p.deck of
                            c :: deckRest ->
                                let
                                    m1 =
                                        Internal.updateSeat h.seat (\s -> { s | deck = deckRest }) m

                                    m2 =
                                        { m1 | center = m1.center ++ [ c ] }

                                    m3 =
                                        if Internal.checkTris m2 then
                                            Internal.burnCenter m2

                                        else
                                            m2

                                    h2 =
                                        { h | left = h.left - 1 }

                                    qFinal =
                                        if h2.left <= 0 then
                                            rest

                                        else
                                            case Internal.seatAt h.seat m3.seats of
                                                Just p2 ->
                                                    if not p2.alive || List.isEmpty p2.deck then
                                                        rest

                                                    else
                                                        h2 :: rest

                                                Nothing ->
                                                    rest

                                    tFinal =
                                        { t | queue = qFinal }

                                    m4 =
                                        { m3 | mode = AtTimer (State tFinal) }
                                in
                                if List.isEmpty qFinal then
                                    finishTimer m4 { t | queue = [] }

                                else
                                    m4

                            [] ->
                                let
                                    m1 =
                                        setTimer { t | queue = rest }
                                in
                                if List.isEmpty rest then
                                    finishTimer m1 { t | queue = [] }

                                else
                                    m1

                    else
                        let
                            m1 =
                                setTimer { t | queue = rest }
                        in
                        if List.isEmpty rest then
                            finishTimer m1 { t | queue = [] }

                        else
                            m1

                Nothing ->
                    let
                        m1 =
                            setTimer { t | queue = rest }
                    in
                    if List.isEmpty rest then
                        finishTimer m1 { t | queue = [] }

                    else
                        m1


finishTimer : Match -> TimerState -> Match
finishTimer m t =
    let
        m1 =
            Internal.checkOut m
    in
    if m1.over then
        { m1 | mode = Internal.playingMode }

    else
        let
            aliveN =
                List.length (Internal.aliveIndices m1)

            r =
                Internal.row aliveN

            tSet =
                max r.min (m1.timerSet - 60)

            next =
                case Internal.seatAt t.first m1.seats of
                    Just p ->
                        if p.alive then
                            t.first

                        else
                            Internal.nextAlive t.first m1

                    Nothing ->
                        Internal.nextAlive t.first m1
        in
        { m1
            | timerSet = tSet
            , discardX = m1.discardX + r.dx
            , timerExpired = False
            , mode = Internal.playingMode
            , next = next
        }
