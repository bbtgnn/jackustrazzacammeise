module Domain.Match.Jack exposing
    ( jackStep
    , startJack
    )

{-| Jack Rosso phase.
-}

import Domain.Card exposing (Card)
import Domain.Match.Cpu as Cpu
import Domain.Match.Internal as Internal exposing (EngineMode(..), JackState, Match)
import Domain.Match.Types exposing (Prompt(..))
import StateMachine exposing (State(..), untag)


startJack : Int -> Card -> Match -> Match
startJack i c m =
    let
        aliveN =
            List.length (Internal.aliveIndices m)
    in
    if aliveN == 2 && not c.special then
        { m | next = Internal.nextAlive i m }

    else
        let
            q =
                Internal.collectTargets i m
        in
        { m
            | mode =
                AtJack
                    (State
                        { owner = i
                        , own = c.special
                        , queue = q
                        , exempt = []
                        }
                    )
        }


jackStep : JackState -> Match -> Match
jackStep j m =
    case j.queue of
        [] ->
            finishJack m j

        seat :: rest ->
            let
                j1 =
                    { j | queue = rest }

                setJack jState =
                    { m | mode = AtJack (State jState) }
            in
            case Internal.seatAt seat m.seats of
                Just p ->
                    if p.alive && not (List.isEmpty p.deck) then
                        case p.deck of
                            c :: deckRest ->
                                let
                                    m1 =
                                        Internal.updateSeat seat (\s -> { s | deck = deckRest }) m

                                    j2 =
                                        if c.rank == "Q" then
                                            { j1 | exempt = j1.exempt ++ [ seat ] }

                                        else
                                            j1

                                    m2 =
                                        { m1
                                            | center = m1.center ++ [ c ]
                                            , mode = AtJack (State j2)
                                        }

                                    m3 =
                                        if Internal.checkTris m2 then
                                            Internal.burnCenter m2

                                        else
                                            m2

                                    jDone =
                                        case m3.mode of
                                            AtJack s ->
                                                untag s

                                            _ ->
                                                j2
                                in
                                if List.isEmpty jDone.queue then
                                    finishJack m3 jDone

                                else
                                    m3

                            [] ->
                                if List.isEmpty rest then
                                    finishJack (setJack j1) j1

                                else
                                    setJack j1

                    else if List.isEmpty rest then
                        finishJack (setJack j1) j1

                    else
                        setJack j1

                Nothing ->
                    if List.isEmpty rest then
                        finishJack (setJack j1) j1

                    else
                        setJack j1


finishJack : Match -> JackState -> Match
finishJack m j =
    let
        m0 =
            { m | mode = Internal.playingMode, next = Internal.nextAlive j.owner m }

        m1 =
            Internal.checkOut m0
    in
    if m1.over then
        m1

    else
        let
            el =
                Internal.aliveIndices m1
                    |> List.filter
                        (\idx ->
                            not (List.member idx j.exempt)
                                && (idx /= j.owner || j.own)
                        )

            isCpu =
                Internal.seatAt j.owner m1.seats |> Maybe.map .cpu |> Maybe.withDefault False

            seatAlive i =
                Internal.seatAt i m1.seats |> Maybe.map .alive |> Maybe.withDefault False
        in
        if List.length el < 2 then
            m1

        else if isCpu then
            Cpu.cpuSwap j.owner el m1

        else
            { m1
                | mode =
                    AtPrompt
                        (State
                            (Swap
                                { seat = j.owner
                                , eligible = el
                                , exempt = List.filter seatAlive j.exempt
                                }
                            )
                        )
            }
