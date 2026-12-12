module Domain.Match.Play exposing
    ( answer
    , step
    )

{-| Play / claim / Regolamento loop (handle↔regolamento↔regFinish).
-}

import Domain.Card as Card exposing (Card)
import Domain.Match.Cpu as Cpu
import Domain.Match.Internal as Internal exposing (EngineMode(..), Match, Pend)
import Domain.Match.Jack as Jack
import Domain.Match.Timer as Timer
import Domain.Match.Types exposing (Answer(..), Prompt(..), RegStage(..), RegState, SwapState)
import Domain.Rng as Rng
import StateMachine exposing (State(..), untag)


step : Match -> Match
step m =
    case m.mode of
        Free _ ->
            stepPlay m

        AtPrompt _ ->
            -- AtPrompt derives phase=Play; same Step path as free Play (quirks-as-contract).
            stepPlay m

        AtJack s ->
            Jack.jackStep (untag s) m

        AtTimer s ->
            Timer.timerStep (untag s) m


stepPlay : Match -> Match
stepPlay m =
    case m.pend of
        Just p ->
            resolvePend p m

        Nothing ->
            if m.timerExpired && m.claim == Nothing then
                Timer.startTimer m

            else
                playOne m


resolvePend : Pend -> Match -> Match
resolvePend p m =
    let
        taken =
            Internal.take p.owner m

        after =
            if p.special then
                Internal.shuffleAll taken

            else
                taken
    in
    { after
        | pend = Nothing
        , next = p.owner
    }


playOne : Match -> Match
playOne m =
    let
        i =
            Internal.fixNext m
    in
    case Internal.seatAt i m.seats of
        Nothing ->
            m

        Just p ->
            if not p.alive then
                m

            else
                case p.deck of
                    [] ->
                        m

                    c :: rest ->
                        let
                            m1 =
                                Internal.updateSeat i (\s -> { s | deck = rest }) m

                            m2 =
                                { m1 | center = m1.center ++ [ c ] }
                        in
                        if Internal.checkTris m2 then
                            let
                                burnedM =
                                    Internal.burnCenter m2
                            in
                            { burnedM
                                | claim = Nothing
                                , next = Internal.nextAlive i burnedM
                            }

                        else
                            handle i c m2


handle : Int -> Card -> Match -> Match
handle i c m =
    let
        inK =
            case m.claim of
                Just cl ->
                    cl.kind == "K"

                Nothing ->
                    False

        first =
            List.length m.center == 1

        abortClaim =
            { m
                | claim = Nothing
                , next = Internal.nextAlive i m
            }

        claimIsLast =
            Maybe.map .last m.claim |> Maybe.withDefault False
    in
    if c.rank == "JK" then
        if first then
            normal i c m

        else if claimIsLast then
            abortClaim

        else
            { m
                | claim = Nothing
                , pend =
                    Just
                        { owner = i
                        , why = "JK"
                        , special = c.special
                        }
                , next = i
            }

    else if c.rank == "RG" then
        if first then
            normal i c m

        else if claimIsLast then
            abortClaim

        else
            regolamentoWithAuto i { m | claim = Nothing }

    else if Card.isRedJ c && not inK then
        if first then
            normal i c m

        else if claimIsLast then
            abortClaim

        else
            Jack.startJack i c { m | claim = Nothing }

    else if c.rank == "Q" && inK then
        { m
            | claim = Nothing
            , next = Internal.nextAlive i m
        }

    else
        case Card.powerName c.rank of
            Just _ ->
                if claimIsLast then
                    abortClaim

                else
                    startClaim i c m

            Nothing ->
                normal i c m


startClaim : Int -> Card -> Match -> Match
startClaim i c m =
    { m
        | claim =
            Just
                { owner = i
                , kind = c.rank
                , left = Card.claimLeftFor c.rank
                , last = False
                }
        , next = Internal.nextPayer i i m
    }


normal : Int -> Card -> Match -> Match
normal i c m =
    case m.claim of
        Nothing ->
            { m | next = Internal.nextAlive i m }

        Just cl ->
            let
                leftAfter : Int
                leftAfter =
                    case ( cl.kind, cl.left ) of
                        ( "K", Nothing ) ->
                            Card.kval c - 1

                        ( _, Just n ) ->
                            n - 1

                        ( _, Nothing ) ->
                            0
            in
            if leftAfter <= 0 then
                { m
                    | claim = Nothing
                    , pend =
                        Just
                            { owner = cl.owner
                            , why = cl.kind
                            , special = False
                            }
                    , next = cl.owner
                }

            else
                { m
                    | claim = Just { cl | left = Just leftAfter }
                    , next = Internal.nextPayer i cl.owner m
                }



-- Regolamento (pick → play only; no order)


{-| When target has ≤kk cards at start of their pick window, take them all (oracle).
-}
regolamentoWithAuto : Int -> Match -> Match
regolamentoWithAuto i m =
    let
        rgCount =
            List.length (List.filter (\c -> c.rank == "RG") m.center)

        kk =
            if rgCount >= 2 then
                2

            else
                1

        targets =
            Internal.collectTargets i m

        isCpu =
            Internal.seatAt i m.seats |> Maybe.map .cpu |> Maybe.withDefault False
    in
    if List.isEmpty targets then
        { m | next = Internal.nextAlive i m }

    else if isCpu then
        cpuRegolamento i kk targets m

    else
        let
            r0 =
                { seat = i
                , kk = kk
                , stage = Pick
                , targets = targets
                , ti = 0
                , left = kk
                , drawn = []
                }

            ( r1, m1 ) =
                regAdvanceMut r0 m
        in
        case r1.stage of
            RegPlay ->
                if List.isEmpty r1.drawn then
                    { m1 | mode = Internal.playingMode, next = Internal.nextAlive i m1 }

                else
                    { m1 | mode = AtPrompt (State (Regolamento r1)) }

            Pick ->
                { m1 | mode = AtPrompt (State (Regolamento r1)) }


{-| Oracle CPU RG path: rand-pick kk (or fewer) from each target, then cpuRegPick + regFinish.
-}
cpuRegolamento : Int -> Int -> List Int -> Match -> Match
cpuRegolamento i kk targets m0 =
    let
        pickFromTarget t ( drawnAcc, mAcc ) =
            let
                deck =
                    Internal.seatAt t mAcc.seats |> Maybe.map .deck |> Maybe.withDefault []

                n =
                    min kk (List.length deck)

                foldOne _ ( drawn1, mCur ) =
                    let
                        d =
                            Internal.seatAt t mCur.seats |> Maybe.map .deck |> Maybe.withDefault []

                        len =
                            List.length d
                    in
                    if len <= 0 then
                        ( drawn1, mCur )

                    else
                        let
                            ( idx, rng1 ) =
                                Rng.randIndex len mCur.rng
                        in
                        case Rng.listTakeAt idx d of
                            Just ( taken, rest ) ->
                                ( drawn1 ++ [ { card = taken, from = t } ]
                                , Internal.updateSeat t (\s -> { s | deck = rest }) { mCur | rng = rng1 }
                                )

                            Nothing ->
                                ( drawn1, mCur )
            in
            List.foldl foldOne ( drawnAcc, mAcc ) (List.range 1 n)

        ( drawn, mDrawn ) =
            List.foldl pickFromTarget ( [], m0 ) targets
    in
    if List.isEmpty drawn then
        { mDrawn | next = Internal.nextAlive i mDrawn }

    else
        let
            playIdx =
                Cpu.cpuRegPick (List.map .card drawn)

            r =
                { seat = i
                , kk = kk
                , stage = RegPlay
                , targets = targets
                , ti = List.length targets
                , left = 0
                , drawn = drawn
                }
        in
        regFinish r playIdx mDrawn


regAdvanceMut : RegState -> Match -> ( RegState, Match )
regAdvanceMut r m =
    case r.stage of
        RegPlay ->
            ( r, m )

        Pick ->
            if r.ti >= List.length r.targets then
                ( { r | stage = RegPlay }, m )

            else
                let
                    t =
                        List.drop r.ti r.targets |> List.head |> Maybe.withDefault -1

                    deck =
                        Internal.seatAt t m.seats |> Maybe.map .deck |> Maybe.withDefault []
                in
                if r.left <= 0 || List.isEmpty deck then
                    regAdvanceMut { r | ti = r.ti + 1, left = r.kk } m

                else if r.left == r.kk && List.length deck <= r.kk then
                    let
                        drawn =
                            r.drawn ++ List.map (\c -> { card = c, from = t }) deck

                        m2 =
                            Internal.updateSeat t (\s -> { s | deck = [] }) m
                    in
                    regAdvanceMut { r | drawn = drawn, ti = r.ti + 1, left = r.kk } m2

                else
                    ( r, m )


answer : Answer -> Match -> Match
answer ans m =
    case m.mode of
        AtPrompt s ->
            case untag s of
                Regolamento r ->
                    answerReg ans r m

                Swap sp ->
                    answerSwap ans sp m

        _ ->
            m


answerReg : Answer -> RegState -> Match -> Match
answerReg ans r m =
    case ( r.stage, ans ) of
        ( Pick, PickFromTarget x ) ->
            let
                t =
                    List.drop r.ti r.targets |> List.head |> Maybe.withDefault -1

                deck =
                    Internal.seatAt t m.seats |> Maybe.map .deck |> Maybe.withDefault []
            in
            if x < 0 || x >= List.length deck then
                m

            else
                case Rng.listTakeAt x deck of
                    Nothing ->
                        m

                    Just ( taken, rest ) ->
                        let
                            m1 =
                                Internal.updateSeat t (\s -> { s | deck = rest }) m

                            r1 =
                                { r
                                    | drawn = r.drawn ++ [ { card = taken, from = t } ]
                                    , left = r.left - 1
                                }

                            ( r2, m2 ) =
                                regAdvanceMut r1 m1
                        in
                        if r2.stage == RegPlay && List.isEmpty r2.drawn then
                            { m2 | mode = Internal.playingMode, next = Internal.nextAlive r.seat m2 }

                        else
                            { m2 | mode = AtPrompt (State (Regolamento r2)) }

        ( RegPlay, PlayDrawn x ) ->
            if x < 0 || x >= List.length r.drawn then
                m

            else
                regFinish r x m

        _ ->
            m


regFinish : RegState -> Int -> Match -> Match
regFinish r playIdx m =
    case List.drop playIdx r.drawn |> List.head of
        Nothing ->
            m

        Just chosen ->
            let
                rest =
                    List.indexedMap Tuple.pair r.drawn
                        |> List.filter (\( idx, _ ) -> idx /= playIdx)
                        |> List.map (\( _, d ) -> d.card)

                -- oracle: push rest+chosen, checkOut first (bail if over), then nextAlive / tris / handle
                m1 =
                    Internal.checkOut
                        { m
                            | mode = Internal.playingMode
                            , center = rest ++ m.center ++ [ chosen.card ]
                        }
            in
            if m1.over then
                m1

            else
                let
                    m2 =
                        { m1 | next = Internal.nextAlive r.seat m1 }
                in
                if Internal.checkTris m2 then
                    Internal.burnCenter m2

                else if m2.timerExpired then
                    m2

                else
                    handle r.seat chosen.card m2


answerSwap : Answer -> SwapState -> Match -> Match
answerSwap ans sp m =
    case ans of
        Done ->
            { m | mode = Internal.playingMode }

        SwapSeats a b ->
            if a /= b && List.member a sp.eligible && List.member b sp.eligible then
                Internal.swapDecks a b m

            else
                m

        _ ->
            m
