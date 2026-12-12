module Domain.Match exposing
    ( Action(..)
    , Answer(..)
    , Card
    , Claim
    , DealConfig
    , LayoutConfig
    , LayoutSeat
    , Match
    , Mode(..)
    , Phase(..)
    , Prompt(..)
    , RegStage(..)
    , RegState
    , Seat
    , SwapState
    , afkMs
    , apply
    , autoResolve
    , autoStep
    , beginWait
    , buildDeck
    , burned
    , center
    , claim
    , cpuRegPick
    , cpuSwap
    , deal
    , discardX
    , fromLayout
    , isJacking
    , isOver
    , isPlaying
    , isPrompting
    , isTiming
    , isWaiting
    , mode
    , nextSeat
    , pendOwner
    , pendSpecial
    , phase
    , prompt
    , promptSeat
    , seatAlive
    , seatIsCpu
    , seats
    , timerExpired
    , timerSet
    , trisCount
    , winner
    )

{-| Pure Match engine: deal, play/claim, specials, AFK / CPU helpers.
-}

import StateMachine exposing (Allowed, State(..), untag)



-- Types


type alias Card =
    { id : Int
    , rank : String
    , suit : String
    , special : Bool
    }


type alias Seat =
    { name : String
    , cpu : Bool
    , deck : List Card
    , alive : Bool
    , outOrder : Int
    }


type alias Claim =
    { owner : Int
    , kind : String
    , left : Maybe Int
    , last : Bool
    }


type RegStage
    = Pick
    | RegPlay


type alias Drawn =
    { card : Card
    , from : Int
    }


type alias RegState =
    { seat : Int
    , kk : Int
    , stage : RegStage
    , targets : List Int
    , ti : Int
    , left : Int
    , drawn : List Drawn
    }


type alias SwapState =
    { seat : Int
    , eligible : List Int
    , exempt : List Int
    }


type Prompt
    = Regolamento RegState
    | Swap SwapState


type Phase
    = Play
    | Jack
    | Timer


type alias Pend =
    { owner : Int
    , why : String
    , special : Bool
    }


type alias JackState =
    { owner : Int
    , own : Bool
    , queue : List Int
    , exempt : List Int
    }


type alias TimerDiscard =
    { seat : Int
    , left : Int
    }


type alias TimerState =
    { queue : List TimerDiscard
    , first : Int
    }


{-| Caller-facing Match Mode: free play / Prompt / Jack / Timer are mutually exclusive.
-}
type Mode
    = Playing
    | Prompting Prompt
    | Jacking
    | Timing


{-| Internal phantom Mode; payloads stay behind the `mode` / `prompt` seam.
-}
type EngineMode
    = Free (State { jacking : Allowed, timing : Allowed, prompting : Allowed } {})
    | AtPrompt (State { playing : Allowed } Prompt)
    | AtJack (State { playing : Allowed, prompting : Allowed } JackState)
    | AtTimer (State { playing : Allowed } TimerState)


type alias Match =
    { seats : List Seat
    , center : List Card
    , claim : Maybe Claim
    , pend : Maybe Pend
    , mode : EngineMode
    , next : Int
    , timerSet : Int
    , discardX : Int
    , timerExpired : Bool
    , over : Bool
    , outN : Int
    , winnerIndex : Maybe Int
    , burned : Int
    , tris : Int
    , rng : Int
    , waiting : Bool
    }


type Answer
    = PickFromTarget Int
    | PlayDrawn Int
    | SwapSeats Int Int
    | Done


type Action
    = Step
    | ExpireTimer
    | Answer Answer
    | ExpireAfk


{-| Oracle AFK window (ms) for wait / Prompt auto-resolve.
-}
afkMs : Int
afkMs =
    10000


type alias DealConfig =
    { names : List String
    , dealer : Int
    , deck : List Card
    }


type alias LayoutSeat =
    { name : String
    , cards : List Card
    , cpu : Bool
    }


type alias LayoutConfig =
    { seats : List LayoutSeat
    , center : List Card
    , next : Int
    , timerSet : Int
    , discardX : Int
    }



-- Constants (oracle)


suits : List String
suits =
    [ "♠", "♥", "♦", "♣" ]


ranks : List String
ranks =
    [ "A", "2", "3", "4", "5", "6", "7", "8", "9", "10", "J", "Q", "K" ]


trisRanks : List String
trisRanks =
    [ "4", "5", "6", "7", "8", "9", "10", "J", "Q" ]


powerName : String -> Maybe String
powerName r =
    case r of
        "A" ->
            Just "Asso"

        "2" ->
            Just "Due"

        "3" ->
            Just "Tre"

        "K" ->
            Just "K"

        _ ->
            Nothing


claimLeftFor : String -> Maybe Int
claimLeftFor r =
    case r of
        "A" ->
            Just 1

        "2" ->
            Just 2

        "3" ->
            Just 3

        "K" ->
            Nothing

        _ ->
            Nothing


{-| Oracle `row(n)` including dx/min for timer tightening.
-}
row : Int -> { t : Int, x : Int, dx : Int, min : Int }
row n =
    if n <= 2 then
        { t = 8, x = 2, dx = 2, min = 90 }

    else if n <= 5 then
        { t = 10, x = 2, dx = 1, min = 120 }

    else if n <= 8 then
        { t = 12, x = 2, dx = 1, min = 120 }

    else
        { t = 15, x = 1, dx = 1, min = 120 }


kval : Card -> Int
kval c =
    if c.rank == "J" then
        11

    else
        String.toInt c.rank |> Maybe.withDefault 0


isRedJ : Card -> Bool
isRedJ c =
    c.rank == "J" && (c.suit == "♥" || c.suit == "♦")


isTrisRank : String -> Bool
isTrisRank r =
    List.member r trisRanks



-- Deck / deal


{-| Unshuffled oracle deck: 2× Scala40 + baffi J♦ + 4 JK (1 speciale) + 2 RG = 110.
-}
buildDeck : List Card
buildDeck =
    let
        scala40 : Int -> ( Int, List Card )
        scala40 startId =
            List.foldl
                (\copy ( id, acc ) ->
                    List.foldl
                        (\s ( id2, acc2 ) ->
                            List.foldl
                                (\r ( id3, acc3 ) ->
                                    let
                                        sp =
                                            copy == 0 && r == "J" && s == "♦"
                                    in
                                    ( id3 + 1, acc3 ++ [ { id = id3, rank = r, suit = s, special = sp } ] )
                                )
                                ( id2, acc2 )
                                ranks
                        )
                        ( id, acc )
                        suits
                )
                ( startId, [] )
                [ 0, 1 ]

        ( afterScala, scalaCards ) =
            scala40 0

        ( afterJk, jkCards ) =
            List.foldl
                (\k ( id, acc ) ->
                    ( id + 1, acc ++ [ { id = id, rank = "JK", suit = "", special = k == 0 } ] )
                )
                ( afterScala, [] )
                (List.range 0 3)

        ( _, rgCards ) =
            List.foldl
                (\_ ( id, acc ) ->
                    ( id + 1, acc ++ [ { id = id, rank = "RG", suit = "", special = False } ] )
                )
                ( afterJk, [] )
                (List.range 0 1)
    in
    scalaCards ++ jkCards ++ rgCards


deal : DealConfig -> Match
deal cfg =
    let
        n =
            List.length cfg.names

        per =
            110 // n

        emptySeats : List Seat
        emptySeats =
            List.map
                (\name ->
                    { name = name
                    , cpu = False
                    , deck = []
                    , alive = True
                    , outOrder = 0
                    }
                )
                cfg.names

        start =
            modBy n (cfg.dealer + 1)

        dealtSeats : List Seat
        dealtSeats =
            List.foldl
                (\card ( i, seats_ ) ->
                    ( modBy n (i + 1), pushCard i card seats_ )
                )
                ( start, emptySeats )
                (List.take (per * n) cfg.deck)
                |> Tuple.second

        centerCards =
            List.drop (per * n) cfg.deck

        band =
            row n
    in
    blankMatch dealtSeats centerCards start (band.t * 60) band.x


fromLayout : LayoutConfig -> Match
fromLayout cfg =
    blankMatch
        (List.map
            (\s ->
                { name = s.name
                , cpu = s.cpu
                , deck = s.cards
                , alive = True
                , outOrder = 0
                }
            )
            cfg.seats
        )
        cfg.center
        cfg.next
        cfg.timerSet
        cfg.discardX


blankMatch : List Seat -> List Card -> Int -> Int -> Int -> Match
blankMatch seats_ center_ next_ tSet x =
    { seats = seats_
    , center = center_
    , claim = Nothing
    , pend = Nothing
    , mode = playingMode
    , next = next_
    , timerSet = tSet
    , discardX = x
    , timerExpired = False
    , over = False
    , outN = 0
    , winnerIndex = Nothing
    , burned = 0
    , tris = 0
    , rng = 1
    , waiting = False
    }


playingMode : EngineMode
playingMode =
    Free (State {})


pushCard : Int -> Card -> List Seat -> List Seat
pushCard i card seats_ =
    List.indexedMap
        (\j s ->
            if j == i then
                { s | deck = s.deck ++ [ card ] }

            else
                s
        )
        seats_



-- Getters


seats : Match -> List Seat
seats m =
    m.seats


center : Match -> List Card
center m =
    m.center


claim : Match -> Maybe Claim
claim m =
    m.claim


mode : Match -> Mode
mode m =
    case m.mode of
        Free _ ->
            Playing

        AtPrompt s ->
            Prompting (untag s)

        AtJack _ ->
            Jacking

        AtTimer _ ->
            Timing


prompt : Match -> Maybe Prompt
prompt m =
    case mode m of
        Prompting p ->
            Just p

        _ ->
            Nothing


promptSeat : Match -> Maybe Int
promptSeat m =
    case mode m of
        Prompting (Regolamento r) ->
            Just r.seat

        Prompting (Swap sp) ->
            Just sp.seat

        _ ->
            Nothing


seatIsCpu : Match -> Int -> Bool
seatIsCpu m i =
    seats m
        |> List.drop i
        |> List.head
        |> Maybe.map .cpu
        |> Maybe.withDefault True


phase : Match -> Phase
phase m =
    case mode m of
        Playing ->
            Play

        Prompting _ ->
            Play

        Jacking ->
            Jack

        Timing ->
            Timer


isPlaying : Match -> Bool
isPlaying m =
    mode m == Playing


isPrompting : Match -> Bool
isPrompting m =
    case mode m of
        Prompting _ ->
            True

        _ ->
            False


isJacking : Match -> Bool
isJacking m =
    mode m == Jacking


isTiming : Match -> Bool
isTiming m =
    mode m == Timing


isOver : Match -> Bool
isOver m =
    m.over


nextSeat : Match -> Int
nextSeat m =
    m.next


timerSet : Match -> Int
timerSet m =
    m.timerSet


discardX : Match -> Int
discardX m =
    m.discardX


timerExpired : Match -> Bool
timerExpired m =
    m.timerExpired


pendOwner : Match -> Maybe Int
pendOwner m =
    Maybe.map .owner m.pend


pendSpecial : Match -> Bool
pendSpecial m =
    Maybe.map .special m.pend |> Maybe.withDefault False


seatAlive : Match -> Int -> Bool
seatAlive m i =
    seatAt i m.seats |> Maybe.map .alive |> Maybe.withDefault False


winner : Match -> Maybe Int
winner m =
    m.winnerIndex


burned : Match -> Int
burned m =
    m.burned


trisCount : Match -> Int
trisCount m =
    m.tris


isWaiting : Match -> Bool
isWaiting m =
    m.waiting


beginWait : Match -> Match
beginWait m =
    if m.over then
        m

    else
        { m | waiting = True }



-- Transition


apply : Action -> Match -> Match
apply action m =
    if m.over then
        m

    else
        case action of
            Step ->
                step { m | waiting = False } |> checkOut

            ExpireTimer ->
                expireTimer m

            Answer ans ->
                answer ans m |> checkOut

            ExpireAfk ->
                expireAfk m


expireTimer : Match -> Match
expireTimer m =
    let
        m1 =
            { m | timerExpired = True }
    in
    case m1.claim of
        Just cl ->
            { m1 | claim = Just { cl | last = True } }

        Nothing ->
            m1


{-| After 10s AFK: one autoStep on Prompt, or Step while waiting (humanTap).
-}
expireAfk : Match -> Match
expireAfk m =
    case prompt m of
        Just _ ->
            autoStep m

        Nothing ->
            if m.waiting then
                apply Step { m | waiting = False }

            else
                m



-- CPU / AFK helpers (oracle cpuRegPick / cpuSwap / autoStep / autoResolve)


{-| Oracle: PRI JK:10 RG:9 A:7 2:6 3:5 K:4.5; red J → 4 always (no special); else +0.5 if special.
-}
cpuRegPick : List Card -> Int
cpuRegPick drawn =
    let
        score c =
            -- oracle: isRedJ(d.c)?4:(PRI[d.c.r]||0)+(d.c.sp?.5:0)
            if isRedJ c then
                4

            else
                let
                    base =
                        case c.rank of
                            "JK" ->
                                10

                            "RG" ->
                                9

                            "A" ->
                                7

                            "2" ->
                                6

                            "3" ->
                                5

                            "K" ->
                                4.5

                            _ ->
                                0

                    bonus =
                        if c.special then
                            0.5

                        else
                            0
                in
                base + bonus

        fold ( idx, c ) ( bestIdx, bestScore ) =
            let
                s =
                    score c
            in
            if s > bestScore then
                ( idx, s )

            else
                ( bestIdx, bestScore )
    in
    List.indexedMap Tuple.pair drawn
        |> List.foldl fold ( 0, -1 )
        |> Tuple.first


{-| Oracle cpuSwap: baffi-owner path vs director path (diff > 4).
-}
cpuSwap : Int -> List Int -> Match -> Match
cpuSwap owner eligible m =
    let
        sz j =
            seatAt j m.seats |> Maybe.map (\s -> List.length s.deck) |> Maybe.withDefault 0

        bySizeDesc a b =
            compare (sz b) (sz a)
    in
    if List.member owner eligible then
        let
            others =
                List.filter (\j -> j /= owner) eligible
                    |> List.sortWith bySizeDesc
        in
        case List.head others of
            Just b ->
                if sz b > sz owner then
                    swapDecks owner b m

                else
                    m

            Nothing ->
                m

    else
        let
            sorted =
                List.sortWith bySizeDesc eligible
        in
        case ( List.head sorted, List.head (List.reverse sorted) ) of
            ( Just big, Just small ) ->
                if sz big - sz small > 4 then
                    swapDecks big small m

                else
                    m

            _ ->
                m


{-| One automatic Prompt answer (oracle autoStep). Omits dead `order` stage.
-}
autoStep : Match -> Match
autoStep m =
    case prompt m of
        Just (Swap sp) ->
            m
                |> cpuSwap sp.seat sp.eligible
                |> (\m1 -> apply (Answer Done) m1)

        Just (Regolamento r) ->
            case r.stage of
                Pick ->
                    let
                        t =
                            List.drop r.ti r.targets |> List.head |> Maybe.withDefault -1

                        deckLen =
                            seatAt t m.seats
                                |> Maybe.map (\s -> List.length s.deck)
                                |> Maybe.withDefault 0
                    in
                    if deckLen <= 0 then
                        m

                    else
                        let
                            ( idx, rng1 ) =
                                randIndex deckLen m.rng
                        in
                        apply (Answer (PickFromTarget idx)) { m | rng = rng1 }

                RegPlay ->
                    let
                        cards =
                            List.map .card r.drawn

                        idx =
                            cpuRegPick cards
                    in
                    apply (Answer (PlayDrawn idx)) m

        Nothing ->
            m


{-| Resolve Prompt fully (oracle autoResolve, max 300 steps).
-}
autoResolve : Match -> Match
autoResolve m =
    autoResolveN 300 m


autoResolveN : Int -> Match -> Match
autoResolveN n m =
    if n <= 0 || prompt m == Nothing || m.over then
        m

    else
        autoResolveN (n - 1) (autoStep m)


randIndex : Int -> Int -> ( Int, Int )
randIndex len seed =
    if len <= 0 then
        ( 0, seed )

    else
        let
            seed1 =
                lcg seed
        in
        ( modBy len seed1, seed1 )


step : Match -> Match
step m =
    case m.mode of
        Free _ ->
            stepPlay m

        AtPrompt _ ->
            -- AtPrompt derives phase=Play; same Step path as free Play (quirks-as-contract).
            stepPlay m

        AtJack s ->
            jackStep (untag s) m

        AtTimer s ->
            timerStep (untag s) m


stepPlay : Match -> Match
stepPlay m =
    case m.pend of
        Just p ->
            resolvePend p m

        Nothing ->
            if m.timerExpired && m.claim == Nothing then
                startTimer m

            else
                playOne m


resolvePend : Pend -> Match -> Match
resolvePend p m =
    let
        taken =
            take p.owner m

        after =
            if p.special then
                shuffleAll taken

            else
                taken
    in
    { after
        | pend = Nothing
        , next = p.owner
    }


take : Int -> Match -> Match
take i m =
    let
        n =
            List.length m.center
    in
    if n == 0 then
        m

    else
        updateSeat i
            (\s -> { s | deck = s.deck ++ m.center })
            { m | center = [] }


playOne : Match -> Match
playOne m =
    let
        i =
            fixNext m
    in
    case seatAt i m.seats of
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
                                updateSeat i (\s -> { s | deck = rest }) m

                            m2 =
                                { m1 | center = m1.center ++ [ c ] }
                        in
                        if checkTris m2 then
                            let
                                burnedM =
                                    burnCenter m2
                            in
                            { burnedM
                                | claim = Nothing
                                , next = nextAlive i burnedM
                            }

                        else
                            handle i c m2


checkTris : Match -> Bool
checkTris m =
    let
        len =
            List.length m.center
    in
    if len < 3 then
        False

    else
        case List.drop (len - 3) m.center of
            a :: b :: c :: _ ->
                a.rank == b.rank && b.rank == c.rank && isTrisRank a.rank

            _ ->
                False


burnCenter : Match -> Match
burnCenter m =
    let
        len =
            List.length m.center
    in
    { m
        | burned = m.burned + len
        , tris = m.tris + 1
        , center = []
        , claim = Nothing
    }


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
                , next = nextAlive i m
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

    else if isRedJ c && not inK then
        if first then
            normal i c m

        else if claimIsLast then
            abortClaim

        else
            startJack i c { m | claim = Nothing }

    else if c.rank == "Q" && inK then
        { m
            | claim = Nothing
            , next = nextAlive i m
        }

    else
        case powerName c.rank of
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
                , left = claimLeftFor c.rank
                , last = False
                }
        , next = nextPayer i i m
    }


normal : Int -> Card -> Match -> Match
normal i c m =
    case m.claim of
        Nothing ->
            { m | next = nextAlive i m }

        Just cl ->
            let
                leftAfter : Int
                leftAfter =
                    case ( cl.kind, cl.left ) of
                        ( "K", Nothing ) ->
                            kval c - 1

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
                    , next = nextPayer i cl.owner m
                }



-- Regolamento (pick → play only; no order)


collectTargets : Int -> Match -> List Int
collectTargets i m =
    let
        go j acc =
            if j == i then
                List.reverse acc

            else
                case seatAt j m.seats of
                    Just s ->
                        if s.alive && not (List.isEmpty s.deck) then
                            go (nextAlive j m) (j :: acc)

                        else
                            go (nextAlive j m) acc

                    Nothing ->
                        List.reverse acc
    in
    go (nextAlive i m) []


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
            collectTargets i m

        isCpu =
            seatAt i m.seats |> Maybe.map .cpu |> Maybe.withDefault False
    in
    if List.isEmpty targets then
        { m | next = nextAlive i m }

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
                    { m1 | mode = playingMode, next = nextAlive i m1 }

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
                    seatAt t mAcc.seats |> Maybe.map .deck |> Maybe.withDefault []

                n =
                    min kk (List.length deck)

                foldOne _ ( drawn1, mCur ) =
                    let
                        d =
                            seatAt t mCur.seats |> Maybe.map .deck |> Maybe.withDefault []

                        len =
                            List.length d
                    in
                    if len <= 0 then
                        ( drawn1, mCur )

                    else
                        let
                            ( idx, rng1 ) =
                                randIndex len mCur.rng
                        in
                        case listTakeAt idx d of
                            Just ( taken, rest ) ->
                                ( drawn1 ++ [ { card = taken, from = t } ]
                                , updateSeat t (\s -> { s | deck = rest }) { mCur | rng = rng1 }
                                )

                            Nothing ->
                                ( drawn1, mCur )
            in
            List.foldl foldOne ( drawnAcc, mAcc ) (List.range 1 n)

        ( drawn, mDrawn ) =
            List.foldl pickFromTarget ( [], m0 ) targets
    in
    if List.isEmpty drawn then
        { mDrawn | next = nextAlive i mDrawn }

    else
        let
            playIdx =
                cpuRegPick (List.map .card drawn)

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
                        seatAt t m.seats |> Maybe.map .deck |> Maybe.withDefault []
                in
                if r.left <= 0 || List.isEmpty deck then
                    regAdvanceMut { r | ti = r.ti + 1, left = r.kk } m

                else if r.left == r.kk && List.length deck <= r.kk then
                    let
                        drawn =
                            r.drawn ++ List.map (\c -> { card = c, from = t }) deck

                        m2 =
                            updateSeat t (\s -> { s | deck = [] }) m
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
                    seatAt t m.seats |> Maybe.map .deck |> Maybe.withDefault []
            in
            if x < 0 || x >= List.length deck then
                m

            else
                case listTakeAt x deck of
                    Nothing ->
                        m

                    Just ( taken, rest ) ->
                        let
                            m1 =
                                updateSeat t (\s -> { s | deck = rest }) m

                            r1 =
                                { r
                                    | drawn = r.drawn ++ [ { card = taken, from = t } ]
                                    , left = r.left - 1
                                }

                            ( r2, m2 ) =
                                regAdvanceMut r1 m1
                        in
                        if r2.stage == RegPlay && List.isEmpty r2.drawn then
                            { m2 | mode = playingMode, next = nextAlive r.seat m2 }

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
                    checkOut
                        { m
                            | mode = playingMode
                            , center = rest ++ m.center ++ [ chosen.card ]
                        }
            in
            if m1.over then
                m1

            else
                let
                    m2 =
                        { m1 | next = nextAlive r.seat m1 }
                in
                if checkTris m2 then
                    burnCenter m2

                else if m2.timerExpired then
                    m2

                else
                    handle r.seat chosen.card m2


answerSwap : Answer -> SwapState -> Match -> Match
answerSwap ans sp m =
    case ans of
        Done ->
            { m | mode = playingMode }

        SwapSeats a b ->
            if a /= b && List.member a sp.eligible && List.member b sp.eligible then
                swapDecks a b m

            else
                m

        _ ->
            m


swapDecks : Int -> Int -> Match -> Match
swapDecks a b m =
    case ( seatAt a m.seats, seatAt b m.seats ) of
        ( Just sa, Just sb ) ->
            m
                |> updateSeat a (\s -> { s | deck = sb.deck })
                |> updateSeat b (\s -> { s | deck = sa.deck })

        _ ->
            m


listTakeAt : Int -> List a -> Maybe ( a, List a )
listTakeAt idx xs =
    let
        before =
            List.take idx xs

        after =
            List.drop idx xs
    in
    case after of
        y :: rest ->
            Just ( y, before ++ rest )

        [] ->
            Nothing



-- Jack Rosso


startJack : Int -> Card -> Match -> Match
startJack i c m =
    let
        aliveN =
            List.length (aliveIndices m)
    in
    if aliveN == 2 && not c.special then
        { m | next = nextAlive i m }

    else
        let
            q =
                collectTargets i m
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
            case seatAt seat m.seats of
                Just p ->
                    if p.alive && not (List.isEmpty p.deck) then
                        case p.deck of
                            c :: deckRest ->
                                let
                                    m1 =
                                        updateSeat seat (\s -> { s | deck = deckRest }) m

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
                                        if checkTris m2 then
                                            burnCenter m2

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
            { m | mode = playingMode, next = nextAlive j.owner m }

        m1 =
            checkOut m0
    in
    if m1.over then
        m1

    else
        let
            el =
                aliveIndices m1
                    |> List.filter
                        (\idx ->
                            not (List.member idx j.exempt)
                                && (idx /= j.owner || j.own)
                        )

            isCpu =
                seatAt j.owner m1.seats |> Maybe.map .cpu |> Maybe.withDefault False
        in
        if List.length el < 2 then
            m1

        else if isCpu then
            cpuSwap j.owner el m1

        else
            { m1
                | mode =
                    AtPrompt
                        (State
                            (Swap
                                { seat = j.owner
                                , eligible = el
                                , exempt = List.filter (\idx -> seatAlive m1 idx) j.exempt
                                }
                            )
                        )
            }



-- Timer


startTimer : Match -> Match
startTimer m =
    let
        s =
            case seatAt m.next m.seats of
                Just p ->
                    if p.alive then
                        m.next

                    else
                        nextAlive m.next m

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
                    nextAlive j m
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
            case seatAt h.seat m.seats of
                Just p ->
                    if p.alive && not (List.isEmpty p.deck) && h.left > 0 then
                        case p.deck of
                            c :: deckRest ->
                                let
                                    m1 =
                                        updateSeat h.seat (\s -> { s | deck = deckRest }) m

                                    m2 =
                                        { m1 | center = m1.center ++ [ c ] }

                                    m3 =
                                        if checkTris m2 then
                                            burnCenter m2

                                        else
                                            m2

                                    h2 =
                                        { h | left = h.left - 1 }

                                    qFinal =
                                        if h2.left <= 0 then
                                            rest

                                        else
                                            case seatAt h.seat m3.seats of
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
            checkOut m
    in
    if m1.over then
        { m1 | mode = playingMode }

    else
        let
            aliveN =
                List.length (aliveIndices m1)

            r =
                row aliveN

            tSet =
                max r.min (m1.timerSet - 60)

            next =
                case seatAt t.first m1.seats of
                    Just p ->
                        if p.alive then
                            t.first

                        else
                            nextAlive t.first m1

                    Nothing ->
                        nextAlive t.first m1
        in
        { m1
            | timerSet = tSet
            , discardX = m1.discardX + r.dx
            , timerExpired = False
            , mode = playingMode
            , next = next
        }



-- Shuffle (JK speciale)


shuffleAll : Match -> Match
shuffleAll m =
    let
        ( seats1, rng1 ) =
            List.foldl
                (\s ( acc, rng ) ->
                    if s.alive then
                        let
                            ( deck1, rng2 ) =
                                fisherYates s.deck rng
                        in
                        ( acc ++ [ { s | deck = deck1 } ], rng2 )

                    else
                        ( acc ++ [ s ], rng )
                )
                ( [], m.rng )
                m.seats
    in
    { m | seats = seats1, rng = rng1 }


{-| Deterministic Fisher–Yates; LCG seed for testable speciale shuffle.
-}
fisherYates : List a -> Int -> ( List a, Int )
fisherYates list seed0 =
    let
        arr =
            List.reverse list

        n =
            List.length arr

        fy i ( xs, seed ) =
            if i <= 0 then
                ( xs, seed )

            else
                let
                    seed1 =
                        lcg seed

                    j =
                        modBy (i + 1) seed1

                    xs1 =
                        swapIndex i j xs
                in
                fy (i - 1) ( xs1, seed1 )
    in
    if n <= 1 then
        ( list, seed0 )

    else
        let
            ( shuffledRev, seedF ) =
                fy (n - 1) ( arr, seed0 )
        in
        ( List.reverse shuffledRev, seedF )


lcg : Int -> Int
lcg s =
    modBy 2147483647 (s * 48271 + 1)


swapIndex : Int -> Int -> List a -> List a
swapIndex i j xs =
    if i == j then
        xs

    else
        let
            a =
                List.drop i xs |> List.head

            b =
                List.drop j xs |> List.head
        in
        case ( a, b ) of
            ( Just ai, Just bj ) ->
                List.indexedMap
                    (\k x ->
                        if k == i then
                            bj

                        else if k == j then
                            ai

                        else
                            x
                    )
                    xs

            _ ->
                xs



-- Elimination


checkOut : Match -> Match
checkOut m =
    if m.over then
        m

    else
        let
            ( seats1, outN1 ) =
                List.foldl
                    (\( i, s ) ( acc, outN ) ->
                        let
                            protected =
                                (case m.claim of
                                    Just cl ->
                                        cl.owner == i

                                    Nothing ->
                                        False
                                )
                                    || (case m.pend of
                                            Just p ->
                                                p.owner == i

                                            Nothing ->
                                                False
                                       )

                            shouldOut =
                                s.alive && List.isEmpty s.deck && not protected
                        in
                        if shouldOut then
                            ( acc ++ [ { s | alive = False, outOrder = outN + 1 } ], outN + 1 )

                        else
                            ( acc ++ [ s ], outN )
                    )
                    ( [], m.outN )
                    (List.indexedMap Tuple.pair m.seats)

            m1 =
                { m | seats = seats1, outN = outN1 }

            aliveIdx =
                aliveIndices m1
        in
        if List.length aliveIdx <= 1 then
            gameOver (List.head aliveIdx) m1

        else
            m1


gameOver : Maybe Int -> Match -> Match
gameOver w m =
    let
        mode1 =
            case m.mode of
                AtPrompt _ ->
                    playingMode

                other ->
                    other
    in
    { m
        | over = True
        , mode = mode1
        , waiting = False
        , winnerIndex = w
    }


aliveIndices : Match -> List Int
aliveIndices m =
    List.indexedMap Tuple.pair m.seats
        |> List.filter (\( _, s ) -> s.alive)
        |> List.map Tuple.first



-- Navigation helpers


seatAt : Int -> List Seat -> Maybe Seat
seatAt i seats_ =
    List.drop i seats_ |> List.head


updateSeat : Int -> (Seat -> Seat) -> Match -> Match
updateSeat i f m =
    { m
        | seats =
            List.indexedMap
                (\j s ->
                    if j == i then
                        f s

                    else
                        s
                )
                m.seats
    }


fixNext : Match -> Int
fixNext m =
    case seatAt m.next m.seats of
        Just s ->
            if s.alive then
                m.next

            else
                case m.claim of
                    Just cl ->
                        nextPayer m.next cl.owner m

                    Nothing ->
                        nextAlive m.next m

        Nothing ->
            m.next


nextAlive : Int -> Match -> Int
nextAlive j m =
    let
        n =
            List.length m.seats

        go k =
            if k > n then
                j

            else
                let
                    idx =
                        modBy n (j + k)
                in
                case seatAt idx m.seats of
                    Just s ->
                        if s.alive && idx /= j then
                            idx

                        else
                            go (k + 1)

                    Nothing ->
                        go (k + 1)
    in
    go 1


nextPayer : Int -> Int -> Match -> Int
nextPayer j owner m =
    let
        n =
            List.length m.seats

        go k =
            if k > n then
                j

            else
                let
                    idx =
                        modBy n (j + k)
                in
                case seatAt idx m.seats of
                    Just s ->
                        if s.alive && idx /= owner then
                            idx

                        else
                            go (k + 1)

                    Nothing ->
                        go (k + 1)
    in
    go 1
