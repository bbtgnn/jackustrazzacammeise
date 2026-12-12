module Domain.Match.SpecialsTest exposing (tests)

{-| Golden sequences for Match specials (slice 2b) — quirks from reference/oracle.html.
-}

import Domain.Match as Match exposing (Card)
import Domain.Match.Types exposing (Action(..), Answer(..), Phase(..), Prompt(..), RegStage(..))
import Expect
import Test exposing (Test, describe, test)


tests : Test
tests =
    describe "Domain.Match specials (2b)"
        [ jkTests
        , firstCardTests
        , qBlocksKTests
        , trisTests
        , jackRossoTests
        , rgPromptTests
        , timerTests
        ]



-- JK / Jolly speciale


jkTests : Test
jkTests =
    describe "JK"
        [ test "JK (not first): clears claim, pend take for player, next stays on player" <|
            \_ ->
                let
                    m0 =
                        layout2
                            [ card 1 "4" "♠" False, card 3 "JK" "" False ]
                            [ card 2 "5" "♥" False, card 4 "6" "♣" False ]

                    afterSetup =
                        Match.apply Step (Match.apply Step m0)

                    afterJk =
                        Match.apply Step afterSetup
                in
                Expect.all
                    [ \_ -> Expect.equal Nothing (Match.claim afterJk)
                    , \_ -> Expect.equal (Just 0) (Match.pendOwner afterJk)
                    , \_ -> Expect.equal False (Match.pendSpecial afterJk)
                    , \_ -> Expect.equal 0 (Match.nextSeat afterJk)
                    , \_ -> Expect.equal 3 (List.length (Match.center afterJk))
                    ]
                    ()
        , test "JK normale: take without shuffle" <|
            \_ ->
                let
                    m0 =
                        layout2
                            [ card 1 "4" "♠" False, card 3 "JK" "" False ]
                            [ card 2 "5" "♥" False, card 4 "6" "♣" False, card 5 "7" "♦" False ]

                    afterJk =
                        Match.apply Step (Match.apply Step (Match.apply Step m0))

                    seat1Before =
                        seatDeck afterJk 1

                    afterTake =
                        Match.apply Step afterJk
                in
                Expect.all
                    [ \_ -> Expect.equal False (Match.pendSpecial afterJk)
                    , \_ -> Expect.equal [] (Match.center afterTake)
                    , \_ -> Expect.equal seat1Before (seatDeck afterTake 1)
                    ]
                    ()
        , test "JK speciale: after take, every alive deck is shuffled (deterministic)" <|
            \_ ->
                let
                    m0 =
                        layout2
                            [ card 1 "4" "♠" False, card 10 "JK" "" True ]
                            [ card 2 "5" "♥" False, card 3 "6" "♣" False, card 4 "7" "♦" False, card 5 "8" "♠" False ]

                    afterJk =
                        Match.apply Step (Match.apply Step (Match.apply Step m0))

                    before =
                        seatDeck afterJk 1

                    afterTake =
                        Match.apply Step afterJk

                    after =
                        seatDeck afterTake 1
                in
                Expect.all
                    [ \_ -> Expect.equal True (Match.pendSpecial afterJk)
                    , \_ -> Expect.equal [] (Match.center afterTake)
                    , \_ -> Expect.notEqual before after
                    , \_ -> Expect.equal (List.sortBy .id before) (List.sortBy .id after)
                    ]
                    ()
        , test "JK mid-claim with claim.last (timer expire): aborts claim, no pend" <|
            \_ ->
                let
                    m0 =
                        layout2
                            [ card 1 "A" "♠" False, card 3 "7" "♣" False ]
                            [ card 2 "JK" "" False, card 4 "5" "♥" False ]

                    afterA =
                        Match.apply Step m0

                    expired =
                        Match.apply ExpireTimer afterA

                    afterJk =
                        Match.apply Step expired
                in
                Expect.all
                    [ \_ -> Expect.equal True (Maybe.withDefault False (Maybe.map .last (Match.claim expired)))
                    , \_ -> Expect.equal Nothing (Match.claim afterJk)
                    , \_ -> Expect.equal Nothing (Match.pendOwner afterJk)
                    , \_ -> Expect.equal 0 (Match.nextSeat afterJk)
                    ]
                    ()
        ]



-- First card inert


firstCardTests : Test
firstCardTests =
    describe "first-card invalid"
        [ test "first-card JK is inert (normal advance, no pend)" <|
            \_ ->
                let
                    m0 =
                        layout2
                            [ card 1 "JK" "" False ]
                            [ card 2 "5" "♥" False ]

                    m1 =
                        Match.apply Step m0
                in
                Expect.all
                    [ \_ -> Expect.equal Nothing (Match.pendOwner m1)
                    , \_ -> Expect.equal Nothing (Match.claim m1)
                    , \_ -> Expect.equal 1 (Match.nextSeat m1)
                    , \_ -> Expect.equal [ card 1 "JK" "" False ] (Match.center m1)
                    ]
                    ()
        , test "first-card RG is inert (no Prompt)" <|
            \_ ->
                let
                    m0 =
                        layout2
                            [ card 1 "RG" "" False ]
                            [ card 2 "5" "♥" False ]

                    m1 =
                        Match.apply Step m0
                in
                Expect.all
                    [ \_ -> Expect.equal Nothing (Match.prompt m1)
                    , \_ -> Expect.equal 1 (Match.nextSeat m1)
                    ]
                    ()
        , test "first-card Jack Rosso is inert (no Jack phase)" <|
            \_ ->
                let
                    m0 =
                        layout2
                            [ redJ 1 False ]
                            [ card 2 "5" "♥" False ]

                    m1 =
                        Match.apply Step m0
                in
                Expect.all
                    [ \_ -> Expect.equal Play (Match.phase m1)
                    , \_ -> Expect.equal 1 (Match.nextSeat m1)
                    ]
                    ()
        ]



-- Q blocks only K


qBlocksKTests : Test
qBlocksKTests =
    describe "K+Q block"
        [ test "Q during K claim clears claim and advances (does not pay)" <|
            \_ ->
                let
                    m0 =
                        layout2
                            [ card 1 "K" "♠" False ]
                            [ card 2 "Q" "♥" False, card 3 "5" "♣" False ]

                    afterK =
                        Match.apply Step m0

                    afterQ =
                        Match.apply Step afterK
                in
                Expect.all
                    [ \_ -> Expect.equal Nothing (Match.claim afterQ)
                    , \_ -> Expect.equal Nothing (Match.pendOwner afterQ)
                    , \_ -> Expect.equal 0 (Match.nextSeat afterQ)
                    , \_ -> Expect.equal 2 (List.length (Match.center afterQ))
                    ]
                    ()
        , test "Q during Asso claim pays normally (does not block)" <|
            \_ ->
                let
                    m0 =
                        layout2
                            [ card 1 "A" "♠" False, card 3 "7" "♣" False ]
                            [ card 2 "Q" "♥" False, card 4 "8" "♦" False ]

                    afterPay =
                        Match.apply Step (Match.apply Step m0)
                in
                Expect.all
                    [ \_ -> Expect.equal Nothing (Match.claim afterPay)
                    , \_ -> Expect.equal (Just 0) (Match.pendOwner afterPay)
                    ]
                    ()
        ]



-- Tris burn


trisTests : Test
trisTests =
    describe "tris burn"
        [ test "tris of 4s burns whole center and clears claim" <|
            \_ ->
                let
                    m0 =
                        layout3
                            [ card 1 "4" "♠" False, card 4 "A" "♠" False ]
                            [ card 2 "4" "♥" False ]
                            [ card 3 "4" "♦" False, card 5 "5" "♣" False ]

                    afterTris =
                        List.foldl (\_ acc -> Match.apply Step acc) m0 (List.range 1 3)
                in
                Expect.all
                    [ \_ -> Expect.equal [] (Match.center afterTris)
                    , \_ -> Expect.equal Nothing (Match.claim afterTris)
                    , \_ -> Expect.equal 0 (Match.nextSeat afterTris)
                    , \_ -> Expect.equal 1 (Match.trisCount afterTris)
                    , \_ -> Expect.equal 3 (Match.burned afterTris)
                    ]
                    ()
        , test "tris ranks include J and Q; A/2/3/K do not tris" <|
            \_ ->
                let
                    mJ =
                        layout3
                            [ card 1 "J" "♠" False, card 10 "5" "♠" False ]
                            [ card 2 "J" "♣" False, card 11 "5" "♣" False ]
                            [ card 3 "J" "♥" False, card 4 "5" "♦" False ]

                    afterJ =
                        List.foldl (\_ acc -> Match.apply Step acc) mJ (List.range 1 3)

                    mA =
                        layout3
                            [ card 1 "A" "♠" False, card 10 "5" "♠" False ]
                            [ card 2 "A" "♥" False, card 11 "5" "♥" False ]
                            [ card 3 "A" "♦" False, card 4 "5" "♣" False ]

                    afterA =
                        List.foldl (\_ acc -> Match.apply Step acc) mA (List.range 1 3)
                in
                Expect.all
                    [ \_ -> Expect.equal [] (Match.center afterJ)
                    , \_ -> Expect.equal 1 (Match.trisCount afterJ)
                    , \_ -> Expect.notEqual [] (Match.center afterA)
                    , \_ -> Expect.equal 0 (Match.trisCount afterA)
                    ]
                    ()
        ]



-- Jack Rosso / baffi


jackRossoTests : Test
jackRossoTests =
    describe "Jack Rosso / baffi"
        [ test "2-seat non-baffi Jack Rosso blocks only (stays Play, no discard queue)" <|
            \_ ->
                let
                    m0 =
                        layout2
                            [ card 1 "4" "♠" False, redJ 3 False ]
                            [ card 2 "5" "♥" False, card 4 "6" "♣" False ]

                    afterJ =
                        Match.apply Step (Match.apply Step (Match.apply Step m0))
                in
                Expect.all
                    [ \_ -> Expect.equal Play (Match.phase afterJ)
                    , \_ -> Expect.equal Nothing (Match.prompt afterJ)
                    , \_ -> Expect.equal 1 (Match.nextSeat afterJ)
                    , \_ -> Expect.equal Nothing (Match.claim afterJ)
                    ]
                    ()
        , test "3-seat Jack Rosso: others discard one then SwapPrompt for non-exempt" <|
            \_ ->
                let
                    m0 =
                        layout3
                            [ card 1 "4" "♠" False, redJ 10 False, card 20 "9" "♠" False ]
                            [ card 2 "5" "♥" False, card 4 "6" "♣" False, card 21 "9" "♥" False ]
                            [ card 3 "7" "♦" False, card 5 "8" "♠" False, card 22 "9" "♦" False ]

                    afterJackCard =
                        Match.apply Step
                            (Match.apply Step
                                (Match.apply Step
                                    (Match.apply Step m0)
                                )
                            )

                    afterDiscards =
                        Match.apply Step (Match.apply Step afterJackCard)
                in
                Expect.all
                    [ \_ -> Expect.equal Jack (Match.phase afterJackCard)
                    , \_ -> Expect.equal Play (Match.phase afterDiscards)
                    , \_ ->
                        case Match.prompt afterDiscards of
                            Just (Swap sp) ->
                                Expect.all
                                    [ \_ -> Expect.equal 0 sp.seat
                                    , \_ -> Expect.equal [ 1, 2 ] sp.eligible
                                    , \_ -> Expect.equal [] sp.exempt
                                    ]
                                    ()

                            _ ->
                                Expect.fail "expected SwapPrompt after Jack discards"
                    ]
                    ()
        , test "Q discard during Jack exempts seat from swap pool" <|
            \_ ->
                let
                    -- baffi so owner stays in pool; seat1 Q-exempt → eligible [0,2]
                    m0 =
                        layout3
                            [ card 1 "4" "♠" False, redJ 10 True, card 20 "9" "♠" False ]
                            [ card 2 "5" "♥" False, card 4 "Q" "♣" False, card 21 "9" "♥" False ]
                            [ card 3 "6" "♦" False, card 5 "7" "♠" False, card 22 "9" "♦" False ]

                    afterJackCard =
                        Match.apply Step
                            (Match.apply Step
                                (Match.apply Step
                                    (Match.apply Step m0)
                                )
                            )

                    afterDiscards =
                        Match.apply Step (Match.apply Step afterJackCard)
                in
                case Match.prompt afterDiscards of
                    Just (Swap sp) ->
                        Expect.all
                            [ \_ -> Expect.equal [ 0, 2 ] sp.eligible
                            , \_ -> Expect.equal [ 1 ] sp.exempt
                            ]
                            ()

                    _ ->
                        Expect.fail "expected SwapPrompt with Q exempt"
        , test "baffi Jack includes own seat in swap eligible pool" <|
            \_ ->
                let
                    m0 =
                        layout3
                            [ card 1 "4" "♠" False, redJ 10 True, card 20 "9" "♠" False ]
                            [ card 2 "5" "♥" False, card 4 "6" "♣" False, card 21 "9" "♥" False ]
                            [ card 3 "7" "♦" False, card 5 "8" "♠" False, card 22 "9" "♦" False ]

                    afterJackCard =
                        Match.apply Step
                            (Match.apply Step
                                (Match.apply Step
                                    (Match.apply Step m0)
                                )
                            )

                    afterDiscards =
                        Match.apply Step (Match.apply Step afterJackCard)
                in
                case Match.prompt afterDiscards of
                    Just (Swap sp) ->
                        Expect.all
                            [ \_ -> Expect.equal True (List.member 0 sp.eligible)
                            , \_ -> Expect.equal True (List.member 1 sp.eligible)
                            , \_ -> Expect.equal True (List.member 2 sp.eligible)
                            ]
                            ()

                    _ ->
                        Expect.fail "expected SwapPrompt with baffi including owner"
        , test "Red J during K claim is not Jack (pays as kval 11)" <|
            \_ ->
                let
                    m0 =
                        layout2
                            [ card 1 "K" "♠" False ]
                            [ redJ 2 False ]

                    after =
                        Match.apply Step (Match.apply Step m0)
                in
                Expect.all
                    [ \_ -> Expect.equal Play (Match.phase after)
                    , \_ ->
                        Expect.equal
                            (Just { owner = 0, kind = "K", left = Just 10, last = False })
                            (claimOf after)
                    ]
                    ()
        , test "Answer Done closes SwapPrompt without swapping" <|
            \_ ->
                let
                    m0 =
                        layout3
                            [ card 1 "4" "♠" False, redJ 10 False, card 20 "9" "♠" False ]
                            [ card 2 "5" "♥" False, card 4 "6" "♣" False, card 21 "9" "♥" False ]
                            [ card 3 "7" "♦" False, card 5 "8" "♠" False, card 22 "9" "♦" False ]

                    afterDiscards =
                        Match.apply Step
                            (Match.apply Step
                                (Match.apply Step
                                    (Match.apply Step
                                        (Match.apply Step
                                            (Match.apply Step m0)
                                        )
                                    )
                                )
                            )

                    closed =
                        Match.apply (Answer Done) afterDiscards
                in
                Expect.equal Nothing (Match.prompt closed)
        ]



-- RG Prompt pick → play (never order)


rgPromptTests : Test
rgPromptTests =
    describe "RG Prompt pick→play"
        [ test "RG opens Prompt at pick; Answer pick then play; never order stage" <|
            \_ ->
                let
                    m0 =
                        layout2
                            [ card 1 "4" "♠" False, card 10 "RG" "" False, card 20 "8" "♠" False ]
                            [ card 2 "5" "♥" False, card 3 "A" "♣" False, card 4 "6" "♦" False ]

                    afterRg =
                        Match.apply Step (Match.apply Step (Match.apply Step m0))

                    afterPick =
                        Match.apply (Answer (PickFromTarget 0)) afterRg

                    afterPlay =
                        Match.apply (Answer (PlayDrawn 0)) afterPick
                in
                Expect.all
                    [ \_ ->
                        case Match.prompt afterRg of
                            Just (Regolamento r) ->
                                Expect.all
                                    [ \_ -> Expect.equal Pick r.stage
                                    , \_ -> Expect.equal 0 r.seat
                                    , \_ -> Expect.equal 1 r.kk
                                    , \_ -> Expect.equal [ 1 ] r.targets
                                    ]
                                    ()

                            _ ->
                                Expect.fail "expected Regolamento pick"
                    , \_ ->
                        case Match.prompt afterPick of
                            Just (Regolamento r) ->
                                Expect.equal RegPlay r.stage

                            _ ->
                                Expect.fail "expected RegPrompt play (never order)"
                    , \_ -> Expect.equal Nothing (Match.prompt afterPlay)
                    , \_ -> Expect.equal (Just { owner = 0, kind = "A", left = Just 1, last = False }) (claimOf afterPlay)
                    , \_ -> Expect.equal 1 (Match.nextSeat afterPlay)
                    ]
                    ()
        , test "RG with two drawn: non-played cards unshift to bottom of center" <|
            \_ ->
                let
                    m0 =
                        layout3
                            [ card 1 "4" "♠" False, card 10 "RG" "" False, card 20 "8" "♠" False ]
                            [ card 2 "5" "♥" False, card 4 "7" "♣" False, card 6 "8" "♦" False ]
                            [ card 3 "6" "♠" False, card 5 "9" "♥" False, card 7 "10" "♣" False ]

                    afterRg =
                        Match.apply Step
                            (Match.apply Step
                                (Match.apply Step
                                    (Match.apply Step m0)
                                )
                            )

                    afterPicks =
                        Match.apply (Answer (PickFromTarget 0))
                            (Match.apply (Answer (PickFromTarget 0)) afterRg)

                    afterPlay =
                        Match.apply (Answer (PlayDrawn 1)) afterPicks

                    centerIds =
                        Match.center afterPlay |> List.map .id
                in
                Expect.all
                    [ \_ ->
                        case Match.prompt afterPicks of
                            Just (Regolamento r) ->
                                Expect.equal RegPlay r.stage

                            _ ->
                                Expect.fail "expected play stage"
                    , \_ ->
                        -- center [4,5,6,RG] ids 1,2,3,10; unshift 7 (id4); push 9 (id5)
                        Expect.equal [ 4, 1, 2, 3, 10, 5 ] centerIds
                    , \_ -> Expect.equal Nothing (Match.prompt afterPlay)
                    ]
                    ()
        , test "double RG in center sets kk=2" <|
            \_ ->
                let
                    -- oracle: kk = center.filter(RG).length >= 2 ? 2 : 1 (counts the RG just played)
                    m0 =
                        Match.fromLayout
                            { seats =
                                [ { name = "A", cards = [ card 10 "RG" "" False, card 20 "8" "♠" False ], cpu = False }
                                , { name = "B", cards = [ card 3 "5" "♥" False, card 4 "6" "♣" False, card 5 "7" "♦" False ], cpu = False }
                                ]
                            , center = [ card 2 "RG" "" False ]
                            , next = 0
                            , timerSet = 480
                            , discardX = 2
                            }

                    afterRg2 =
                        Match.apply Step m0
                in
                case Match.prompt afterRg2 of
                    Just (Regolamento r) ->
                        Expect.equal 2 r.kk

                    _ ->
                        Expect.fail "expected Regolamento with kk=2"
        ]



-- Timer expire + band tightening


timerTests : Test
timerTests =
    describe "timer expire + band"
        [ test "ExpireTimer with no claim → next Step starts Timer discard phase" <|
            \_ ->
                let
                    m0 =
                        layout2
                            [ card 1 "4" "♠" False, card 3 "5" "♣" False, card 5 "6" "♦" False ]
                            [ card 2 "7" "♥" False, card 4 "8" "♠" False, card 6 "9" "♣" False ]

                    expired =
                        Match.apply ExpireTimer m0

                    started =
                        Match.apply Step expired
                in
                Expect.all
                    [ \_ -> Expect.equal True (Match.timerExpired expired)
                    , \_ -> Expect.equal Timer (Match.phase started)
                    , \_ -> Expect.equal True (Match.timerExpired started)
                    ]
                    ()
        , test "timer discard x each then tighten tSet/x via row(alive)" <|
            \_ ->
                let
                    m0 =
                        Match.fromLayout
                            { seats =
                                [ { name = "A", cards = [ card 1 "4" "♠" False, card 3 "5" "♣" False, card 5 "6" "♦" False, card 7 "7" "♠" False ], cpu = False }
                                , { name = "B", cards = [ card 2 "8" "♥" False, card 4 "9" "♠" False, card 6 "10" "♣" False, card 8 "J" "♦" False ], cpu = False }
                                ]
                            , center = []
                            , next = 0
                            , timerSet = 480
                            , discardX = 2
                            }

                    started =
                        Match.apply Step (Match.apply ExpireTimer m0)

                    finished =
                        List.foldl (\_ acc -> Match.apply Step acc) started (List.range 1 4)
                in
                Expect.all
                    [ \_ -> Expect.equal Play (Match.phase finished)
                    , \_ -> Expect.equal False (Match.timerExpired finished)
                    , \_ -> Expect.equal 420 (Match.timerSet finished)
                    , \_ -> Expect.equal 4 (Match.discardX finished)
                    , \_ -> Expect.equal 0 (Match.nextSeat finished)
                    , \_ -> Expect.equal [ 2, 2 ] (seatCounts finished)
                    ]
                    ()
        , test "ExpireTimer mid-claim sets claim.last; power then aborts without take" <|
            \_ ->
                let
                    m0 =
                        layout2
                            [ card 1 "A" "♠" False, card 3 "7" "♣" False ]
                            [ card 2 "2" "♥" False, card 4 "5" "♦" False ]

                    afterA =
                        Match.apply Step m0

                    expired =
                        Match.apply ExpireTimer afterA

                    afterPower =
                        Match.apply Step expired
                in
                Expect.all
                    [ \_ -> Expect.equal True (Maybe.withDefault False (Maybe.map .last (Match.claim expired)))
                    , \_ -> Expect.equal Nothing (Match.claim afterPower)
                    , \_ -> Expect.equal Nothing (Match.pendOwner afterPower)
                    ]
                    ()
        ]



-- Helpers


card : Int -> String -> String -> Bool -> Card
card id rank suit special =
    { id = id, rank = rank, suit = suit, special = special }


redJ : Int -> Bool -> Card
redJ id baffi =
    { id = id, rank = "J", suit = "♥", special = baffi }


layout2 : List Card -> List Card -> Match.Match
layout2 a b =
    Match.fromLayout
        { seats =
            [ { name = "A", cards = a, cpu = False }
            , { name = "B", cards = b, cpu = False }
            ]
        , center = []
        , next = 0
        , timerSet = 480
        , discardX = 2
        }


layout3 : List Card -> List Card -> List Card -> Match.Match
layout3 a b c =
    Match.fromLayout
        { seats =
            [ { name = "A", cards = a, cpu = False }
            , { name = "B", cards = b, cpu = False }
            , { name = "C", cards = c, cpu = False }
            ]
        , center = []
        , next = 0
        , timerSet = 600
        , discardX = 2
        }


seatCounts : Match.Match -> List Int
seatCounts m =
    Match.seats m |> List.map (\s -> List.length s.deck)


seatDeck : Match.Match -> Int -> List Card
seatDeck m i =
    Match.seats m
        |> List.drop i
        |> List.head
        |> Maybe.map .deck
        |> Maybe.withDefault []


claimOf : Match.Match -> Maybe { owner : Int, kind : String, left : Maybe Int, last : Bool }
claimOf m =
    Match.claim m
        |> Maybe.map
            (\c ->
                { owner = c.owner
                , kind = c.kind
                , left = c.left
                , last = c.last
                }
            )
