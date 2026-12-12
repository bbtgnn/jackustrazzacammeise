module Domain.Match.AfkTest exposing (tests)

{-| AFK / autoResolve / CPU helpers (slice 2c) — quirks from reference/oracle.html.
-}

import Domain.Match as Match exposing (Card)
import Domain.Match.Types exposing (Action(..), Answer(..), Prompt(..), RegStage(..))
import Expect
import Test exposing (Test, describe, test)


tests : Test
tests =
    describe "Domain.Match AFK / CPU (2c)"
        [ cpuRegPickTests
        , cpuSwapTests
        , autoStepTests
        , expireAfkTests
        , vocabularyAndAfkConstant
        ]



-- cpuRegPick: PRI JK:10 RG:9 A:7 2:6 3:5 K:4.5; red J → 4 always; else special +0.5


cpuRegPickTests : Test
cpuRegPickTests =
    describe "cpuRegPick"
        [ test "empty drawn → index 0" <|
            \_ ->
                Expect.equal 0 (Match.cpuRegPick [])
        , test "JK beats RG and A" <|
            \_ ->
                Expect.equal 1
                    (Match.cpuRegPick
                        [ card 1 "A" "♠" False
                        , card 2 "JK" "" False
                        , card 3 "RG" "" False
                        ]
                    )
        , test "speciale adds 0.5: JK speciale beats plain JK" <|
            \_ ->
                Expect.equal 1
                    (Match.cpuRegPick
                        [ card 1 "JK" "" False
                        , card 2 "JK" "" True
                        ]
                    )
        , test "red J scores 4 (below K 4.5)" <|
            \_ ->
                Expect.equal 1
                    (Match.cpuRegPick
                        [ redJ 1 False
                        , card 2 "K" "♠" False
                        ]
                    )
        , test "baffi red J still scores 4 (no special bonus; loses to K)" <|
            \_ ->
                -- oracle: isRedJ ? 4 : PRI + (sp ? 0.5); baffi must not beat K at 4.5
                Expect.equal 1
                    (Match.cpuRegPick
                        [ redJ 1 True
                        , card 2 "K" "♠" False
                        ]
                    )
        , test "among equals, first highest wins (stable)" <|
            \_ ->
                Expect.equal 0
                    (Match.cpuRegPick
                        [ card 1 "A" "♠" False
                        , card 2 "A" "♥" False
                        ]
                    )
        ]



-- cpuSwap heuristics


cpuSwapTests : Test
cpuSwapTests =
    describe "cpuSwap"
        [ test "owner in eligible: swaps with largest other when bigger than own" <|
            \_ ->
                let
                    m0 =
                        layout3cpu
                            [ card 1 "4" "♠" False ]
                            [ card 2 "5" "♥" False, card 3 "6" "♦" False, card 4 "7" "♣" False ]
                            [ card 5 "8" "♠" False ]

                    m1 =
                        Match.cpuSwap 0 [ 0, 1, 2 ] m0
                in
                Expect.all
                    [ \_ -> Expect.equal 3 (List.length (seatDeck m1 0))
                    , \_ -> Expect.equal 1 (List.length (seatDeck m1 1))
                    ]
                    ()
        , test "owner in eligible: no swap when own deck is largest" <|
            \_ ->
                let
                    m0 =
                        layout3cpu
                            [ card 1 "4" "♠" False, card 2 "5" "♥" False, card 3 "6" "♦" False ]
                            [ card 4 "7" "♣" False ]
                            [ card 5 "8" "♠" False ]

                    m1 =
                        Match.cpuSwap 0 [ 0, 1, 2 ] m0
                in
                Expect.equal (seatDeck m0 0) (seatDeck m1 0)
        , test "owner not in eligible: swaps biggest↔smallest when size diff > 4" <|
            \_ ->
                let
                    m0 =
                        layout3cpu
                            [ card 1 "4" "♠" False ]
                            (List.range 1 6 |> List.map (\i -> card i "5" "♥" False))
                            [ card 10 "8" "♠" False ]

                    m1 =
                        Match.cpuSwap 0 [ 1, 2 ] m0
                in
                Expect.all
                    [ \_ -> Expect.equal 1 (List.length (seatDeck m1 1))
                    , \_ -> Expect.equal 6 (List.length (seatDeck m1 2))
                    ]
                    ()
        , test "owner not in eligible: no swap when size diff ≤ 4" <|
            \_ ->
                let
                    m0 =
                        layout3cpu
                            [ card 1 "4" "♠" False ]
                            [ card 2 "5" "♥" False, card 3 "6" "♦" False, card 4 "7" "♣" False ]
                            [ card 5 "8" "♠" False ]

                    m1 =
                        Match.cpuSwap 0 [ 1, 2 ] m0
                in
                Expect.all
                    [ \_ -> Expect.equal 3 (List.length (seatDeck m1 1))
                    , \_ -> Expect.equal 1 (List.length (seatDeck m1 2))
                    ]
                    ()
        ]



-- autoStep / autoResolve


autoStepTests : Test
autoStepTests =
    describe "autoStep / autoResolve"
        [ test "autoStep on RegPlay picks via cpuRegPick and finishes Prompt" <|
            \_ ->
                let
                    -- seat1 first card is normal so RG opens; remaining deck starts with JK
                    m0 =
                        layout2
                            [ card 1 "4" "♠" False, card 10 "RG" "" False, card 20 "8" "♠" False ]
                            [ card 2 "5" "♥" False, card 3 "JK" "" False, card 4 "7" "♣" False ]

                    afterRg =
                        Match.apply Step (Match.apply Step (Match.apply Step m0))

                    afterPick =
                        Match.apply (Answer (PickFromTarget 0)) afterRg

                    afterAuto =
                        Match.autoStep afterPick
                in
                Expect.all
                    [ \_ -> Expect.equal Nothing (Match.prompt afterAuto)
                    , \_ -> Expect.equal "JK" (centerTopRank afterAuto)
                    ]
                    ()
        , test "autoStep on Reg pick draws a card from target (rng)" <|
            \_ ->
                let
                    m0 =
                        layout2
                            [ card 1 "4" "♠" False, card 10 "RG" "" False, card 20 "8" "♠" False ]
                            [ card 2 "5" "♥" False, card 3 "A" "♣" False, card 4 "6" "♦" False ]

                    afterRg =
                        Match.apply Step (Match.apply Step (Match.apply Step m0))

                    afterAuto =
                        Match.autoStep afterRg
                in
                case Match.prompt afterAuto of
                    Just (Regolamento r) ->
                        Expect.all
                            [ \_ -> Expect.equal RegPlay r.stage
                            , \_ -> Expect.equal 1 (List.length r.drawn)
                            ]
                            ()

                    _ ->
                        Expect.fail "expected play stage after one auto pick"
        , test "autoResolve clears Swap Prompt via cpuSwap + Done" <|
            \_ ->
                let
                    m0 =
                        layout3
                            [ card 1 "4" "♠" False, redJ 10 False, card 20 "9" "♠" False ]
                            [ card 2 "5" "♥" False, card 4 "6" "♣" False, card 21 "9" "♥" False ]
                            [ card 3 "7" "♦" False, card 5 "8" "♠" False, card 22 "9" "♦" False ]

                    afterDiscards =
                        List.foldl (\_ acc -> Match.apply Step acc) m0 (List.range 1 6)

                    resolved =
                        Match.autoResolve afterDiscards
                in
                Expect.equal Nothing (Match.prompt resolved)
        , test "CPU seat RG auto-finishes without leaving Prompt" <|
            \_ ->
                let
                    -- After 4 then 5, CPU RG; B keeps a spare so draining A does not end the Match
                    m0 =
                        Match.fromLayout
                            { seats =
                                [ { name = "CPU", cards = [ card 1 "4" "♠" False, card 10 "RG" "" False, card 20 "8" "♠" False ], cpu = True }
                                , { name = "B", cards = [ card 2 "5" "♥" False, card 3 "A" "♣" False, card 4 "9" "♦" False ], cpu = False }
                                ]
                            , center = []
                            , next = 0
                            , timerSet = 480
                            , discardX = 2
                            }

                    afterRg =
                        Match.apply Step (Match.apply Step (Match.apply Step m0))
                in
                Expect.all
                    [ \_ -> Expect.equal Nothing (Match.prompt afterRg)
                    , \_ -> Expect.equal "A" (centerTopRank afterRg)
                    , \_ -> Expect.equal (Just { owner = 0, kind = "A", left = Just 1, last = False }) (claimOf afterRg)
                    ]
                    ()
        , test "CPU RG draining 1-card target: checkOut before handle (dead before nextPayer)" <|
            \_ ->
                -- oracle regFinish: checkOut(); if over return; else nextAlive then handle.
                -- Drained seat must be dead before claim/nextPayer, else next is alive+empty and playOne no-ops.
                -- Non-empty center so RG is not first-card invalid.
                let
                    m0 =
                        Match.fromLayout
                            { seats =
                                [ { name = "CPU", cards = [ card 1 "RG" "" False, card 20 "8" "♠" False ], cpu = True }
                                , { name = "B", cards = [ card 2 "A" "♣" False ], cpu = False }
                                , { name = "C", cards = [ card 3 "5" "♥" False, card 4 "6" "♦" False, card 5 "7" "♠" False ], cpu = False }
                                ]
                            , center = [ card 99 "4" "♠" False ]
                            , next = 0
                            , timerSet = 600
                            , discardX = 2
                            }

                    afterRg =
                        Match.apply Step m0

                    next =
                        Match.nextSeat afterRg
                in
                Expect.all
                    [ \_ -> Expect.equal False (Match.seatAlive afterRg 1)
                    , \_ -> Expect.equal "A" (centerTopRank afterRg)
                    , \_ -> Expect.equal (Just { owner = 0, kind = "A", left = Just 1, last = False }) (claimOf afterRg)
                    , \_ -> Expect.equal True (Match.seatAlive afterRg next)
                    , \_ -> Expect.equal 2 next
                    ]
                    ()
        , test "CPU RG draining last opponent: checkOut before handle ends Match without claim" <|
            \_ ->
                let
                    m0 =
                        Match.fromLayout
                            { seats =
                                [ { name = "CPU", cards = [ card 1 "RG" "" False, card 20 "8" "♠" False ], cpu = True }
                                , { name = "B", cards = [ card 2 "A" "♣" False ], cpu = False }
                                ]
                            , center = [ card 99 "4" "♠" False ]
                            , next = 0
                            , timerSet = 480
                            , discardX = 2
                            }

                    afterRg =
                        Match.apply Step m0
                in
                Expect.all
                    [ \_ -> Expect.equal True (Match.isOver afterRg)
                    , \_ -> Expect.equal (Just 0) (Match.winner afterRg)
                    , \_ -> Expect.equal Nothing (Match.claim afterRg)
                    ]
                    ()
        ]



-- ExpireAfk (10s wait / prompt)


expireAfkTests : Test
expireAfkTests =
    describe "ExpireAfk"
        [ test "ExpireAfk with Prompt runs autoStep" <|
            \_ ->
                let
                    m0 =
                        layout2
                            [ card 1 "4" "♠" False, card 10 "RG" "" False, card 20 "8" "♠" False ]
                            [ card 2 "5" "♥" False, card 3 "JK" "" False, card 4 "7" "♣" False ]

                    afterPick =
                        Match.apply (Answer (PickFromTarget 0))
                            (Match.apply Step (Match.apply Step (Match.apply Step m0)))

                    afterAfk =
                        Match.apply ExpireAfk afterPick
                in
                Expect.all
                    [ \_ -> Expect.equal Nothing (Match.prompt afterAfk)
                    , \_ -> Expect.equal "JK" (centerTopRank afterAfk)
                    ]
                    ()
        , test "ExpireAfk while waiting Steps like humanTap" <|
            \_ ->
                let
                    m0 =
                        layout2
                            [ card 1 "4" "♠" False, card 3 "5" "♣" False ]
                            [ card 2 "6" "♥" False, card 4 "7" "♦" False ]

                    waiting =
                        Match.beginWait m0

                    afterAfk =
                        Match.apply ExpireAfk waiting
                in
                Expect.all
                    [ \_ -> Expect.equal True (Match.isWaiting waiting)
                    , \_ -> Expect.equal False (Match.isWaiting afterAfk)
                    , \_ -> Expect.equal 1 (Match.nextSeat afterAfk)
                    , \_ -> Expect.equal 1 (List.length (Match.center afterAfk))
                    ]
                    ()
        , test "ExpireAfk with neither wait nor Prompt is a no-op" <|
            \_ ->
                let
                    m0 =
                        layout2
                            [ card 1 "4" "♠" False ]
                            [ card 2 "5" "♥" False ]
                in
                Expect.equal m0 (Match.apply ExpireAfk m0)
        , test "scripted 2-seat: ExpireAfk on wait reaches game-over" <|
            \_ ->
                let
                    m0 =
                        layout2
                            [ card 1 "4" "♠" False, card 3 "5" "♣" False ]
                            [ card 2 "6" "♥" False ]

                    m1 =
                        Match.apply ExpireAfk (Match.beginWait m0)

                    m2 =
                        Match.apply ExpireAfk (Match.beginWait m1)
                in
                Expect.all
                    [ \_ -> Expect.equal True (Match.isOver m2)
                    , \_ -> Expect.equal (Just 0) (Match.winner m2)
                    ]
                    ()
        ]


vocabularyAndAfkConstant : Test
vocabularyAndAfkConstant =
    describe "vocabulary + AFK constant"
        [ test "afkMs is 10000 (oracle AFK)" <|
            \_ ->
                Expect.equal 10000 Match.afkMs
        , test "Prompt / Claim / Seat getters remain on Match API" <|
            \_ ->
                let
                    m =
                        layout2 [ card 1 "A" "♠" False ] [ card 2 "4" "♥" False ]

                    after =
                        Match.apply Step m
                in
                Expect.all
                    [ \_ -> Expect.equal Nothing (Match.prompt after)
                    , \_ -> Expect.notEqual Nothing (Match.claim after)
                    , \_ -> Expect.equal 2 (List.length (Match.seats after))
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


layout3cpu : List Card -> List Card -> List Card -> Match.Match
layout3cpu a b c =
    Match.fromLayout
        { seats =
            [ { name = "A", cards = a, cpu = True }
            , { name = "B", cards = b, cpu = False }
            , { name = "C", cards = c, cpu = False }
            ]
        , center = []
        , next = 0
        , timerSet = 600
        , discardX = 2
        }


seatDeck : Match.Match -> Int -> List Card
seatDeck m i =
    Match.seats m
        |> List.drop i
        |> List.head
        |> Maybe.map .deck
        |> Maybe.withDefault []


centerTopRank : Match.Match -> String
centerTopRank m =
    Match.center m
        |> List.reverse
        |> List.head
        |> Maybe.map .rank
        |> Maybe.withDefault ""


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
