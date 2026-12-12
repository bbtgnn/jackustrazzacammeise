module Domain.Match.CoreTest exposing (tests)

import Domain.Match as Match exposing (Card)
import Domain.Match.Types exposing (Action(..), Phase(..))
import Expect
import Test exposing (Test, describe, test)


tests : Test
tests =
    describe "Domain.Match core (2a)"
        [ dealTests
        , playAndClaimTests
        , gameOverTests
        ]



-- Deal sizes from oracle: deck = 110, per = floor(110/n), remainder → center


dealTests : Test
dealTests =
    describe "deal"
        [ test "2 seats: each gets 55, center empty" <|
            \_ ->
                let
                    m =
                        Match.deal
                            { names = [ "A", "B" ]
                            , dealer = 0
                            , deck = Match.buildDeck
                            }
                in
                Expect.all
                    [ \_ -> Expect.equal [ 55, 55 ] (seatCounts m)
                    , \_ -> Expect.equal 0 (List.length (Match.center m))
                    , \_ -> Expect.equal Play (Match.phase m)
                    , \_ -> Expect.equal False (Match.isOver m)
                    , \_ -> Expect.equal 1 (Match.nextSeat m)
                    ]
                    ()
        , test "5 seats: each gets 22, center empty" <|
            \_ ->
                let
                    m =
                        Match.deal
                            { names = [ "A", "B", "C", "D", "E" ]
                            , dealer = 2
                            , deck = Match.buildDeck
                            }
                in
                Expect.all
                    [ \_ -> Expect.equal [ 22, 22, 22, 22, 22 ] (seatCounts m)
                    , \_ -> Expect.equal 0 (List.length (Match.center m))
                    , \_ -> Expect.equal 3 (Match.nextSeat m)
                    ]
                    ()
        , test "3 seats: each gets 36, 2 remain in center" <|
            \_ ->
                let
                    m =
                        Match.deal
                            { names = [ "A", "B", "C" ]
                            , dealer = 0
                            , deck = Match.buildDeck
                            }
                in
                Expect.all
                    [ \_ -> Expect.equal [ 36, 36, 36 ] (seatCounts m)
                    , \_ -> Expect.equal 2 (List.length (Match.center m))
                    ]
                    ()
        , test "timer band row(n): 2 → tSet 480s x=2; 5 → 600s x=2" <|
            \_ ->
                let
                    m2 =
                        Match.deal
                            { names = [ "A", "B" ]
                            , dealer = 0
                            , deck = Match.buildDeck
                            }

                    m5 =
                        Match.deal
                            { names = [ "A", "B", "C", "D", "E" ]
                            , dealer = 0
                            , deck = Match.buildDeck
                            }
                in
                Expect.all
                    [ \_ -> Expect.equal 480 (Match.timerSet m2)
                    , \_ -> Expect.equal 2 (Match.discardX m2)
                    , \_ -> Expect.equal 600 (Match.timerSet m5)
                    , \_ -> Expect.equal 2 (Match.discardX m5)
                    ]
                    ()
        ]



-- Claim A/2/3/K from oracle handle/normal/take


playAndClaimTests : Test
playAndClaimTests =
    describe "play and claims"
        [ test "normal card: moves to center and advances next" <|
            \_ ->
                let
                    m0 =
                        layout2
                            [ card 1 "4" "♠" ]
                            [ card 2 "5" "♥" ]

                    m1 =
                        Match.apply Step m0
                in
                Expect.all
                    [ \_ -> Expect.equal [ card 1 "4" "♠" ] (Match.center m1)
                    , \_ -> Expect.equal 1 (Match.nextSeat m1)
                    , \_ -> Expect.equal [ 0, 1 ] (seatCounts m1)
                    , \_ -> Expect.equal Nothing (Match.claim m1)
                    ]
                    ()
        , test "Asso claim: one payment then pend take to claim owner" <|
            \_ ->
                let
                    -- seat1 keeps a spare so checkOut does not end the Match before take
                    m0 =
                        layout2
                            [ card 1 "A" "♠", card 3 "7" "♣" ]
                            [ card 2 "4" "♥", card 4 "8" "♦" ]

                    afterA =
                        Match.apply Step m0

                    afterPay =
                        Match.apply Step afterA

                    afterTake =
                        Match.apply Step afterPay
                in
                Expect.all
                    [ \_ ->
                        Expect.equal
                            (Just { owner = 0, kind = "A", left = Just 1, last = False })
                            (claimOf afterA)
                    , \_ -> Expect.equal 1 (Match.nextSeat afterA)
                    , \_ -> Expect.equal Nothing (Match.claim afterPay)
                    , \_ -> Expect.equal (Just 0) (Match.pendOwner afterPay)
                    , \_ -> Expect.equal 0 (Match.nextSeat afterPay)
                    , \_ -> Expect.equal [] (Match.center afterTake)
                    , \_ -> Expect.equal Nothing (Match.pendOwner afterTake)
                    , \_ ->
                        -- owner had 7 left + took A and 4; seat1 still has 8
                        Expect.equal [ 3, 1 ] (seatCounts afterTake)
                    ]
                    ()
        , test "Due claim: needs two payments before take" <|
            \_ ->
                let
                    m0 =
                        layout2
                            [ card 1 "2" "♠", card 9 "9" "♣" ]
                            [ card 2 "4" "♥", card 3 "5" "♦", card 4 "6" "♣" ]

                    after2 =
                        Match.apply Step m0

                    afterPay1 =
                        Match.apply Step after2

                    afterPay2 =
                        Match.apply Step afterPay1
                in
                Expect.all
                    [ \_ ->
                        Expect.equal
                            (Just { owner = 0, kind = "2", left = Just 2, last = False })
                            (claimOf after2)
                    , \_ ->
                        Expect.equal
                            (Just { owner = 0, kind = "2", left = Just 1, last = False })
                            (claimOf afterPay1)
                    , \_ -> Expect.equal Nothing (Match.claim afterPay2)
                    , \_ -> Expect.equal (Just 0) (Match.pendOwner afterPay2)
                    , \_ -> Expect.equal 3 (List.length (Match.center afterPay2))
                    ]
                    ()
        , test "Tre claim: three payments among subsequent seats (5 seats)" <|
            \_ ->
                let
                    -- seat0 plays 3; payers are 1,2,3 (skip owner); each pays once
                    m0 =
                        layout5
                            [ card 1 "3" "♠" ]
                            [ card 2 "4" "♥" ]
                            [ card 3 "5" "♦" ]
                            [ card 4 "6" "♣" ]
                            [ card 5 "7" "♠" ]

                    after3 =
                        Match.apply Step m0

                    afterP1 =
                        Match.apply Step after3

                    afterP2 =
                        Match.apply Step afterP1

                    afterP3 =
                        Match.apply Step afterP2
                in
                Expect.all
                    [ \_ ->
                        Expect.equal
                            (Just { owner = 0, kind = "3", left = Just 3, last = False })
                            (claimOf after3)
                    , \_ -> Expect.equal 1 (Match.nextSeat after3)
                    , \_ -> Expect.equal 2 (Match.nextSeat afterP1)
                    , \_ -> Expect.equal 3 (Match.nextSeat afterP2)
                    , \_ -> Expect.equal Nothing (Match.claim afterP3)
                    , \_ -> Expect.equal (Just 0) (Match.pendOwner afterP3)
                    ]
                    ()
        , test "K claim: next card sets left = kval-1 (J→11 → left 10)" <|
            \_ ->
                let
                    m0 =
                        layout2
                            [ card 1 "K" "♠" ]
                            [ card 2 "J" "♣" ]

                    afterK =
                        Match.apply Step m0

                    afterJ =
                        Match.apply Step afterK
                in
                Expect.all
                    [ \_ ->
                        Expect.equal
                            (Just { owner = 0, kind = "K", left = Nothing, last = False })
                            (claimOf afterK)
                    , \_ ->
                        Expect.equal
                            (Just { owner = 0, kind = "K", left = Just 10, last = False })
                            (claimOf afterJ)
                    , \_ -> Expect.equal 1 (Match.nextSeat afterJ)
                    ]
                    ()
        , test "power card during claim resets claim (A answers A)" <|
            \_ ->
                let
                    m0 =
                        layout2
                            [ card 1 "A" "♠" ]
                            [ card 2 "2" "♥" ]

                    afterA =
                        Match.apply Step m0

                    after2 =
                        Match.apply Step afterA
                in
                Expect.all
                    [ \_ ->
                        Expect.equal
                            (Just { owner = 1, kind = "2", left = Just 2, last = False })
                            (claimOf after2)
                    , \_ -> Expect.equal 0 (Match.nextSeat after2)
                    ]
                    ()
        ]


gameOverTests : Test
gameOverTests =
    describe "elimination and game-over"
        [ test "2 seats: emptying deck eliminates; last alive → over" <|
            \_ ->
                let
                    -- seat0 plays 4 (normal); seat1 has empty deck after deal layout
                    -- seat1 starts with 1 card, plays it, then empty → out on checkOut
                    -- unless protected by claim/pend
                    m0 =
                        layout2
                            [ card 1 "4" "♠", card 3 "5" "♣" ]
                            [ card 2 "6" "♥" ]

                    -- seat0 plays 4 → next=1
                    m1 =
                        Match.apply Step m0

                    -- seat1 plays 6 → next=0; seat1 deck empty → eliminated; seat0 still alive → over
                    m2 =
                        Match.apply Step m1
                in
                Expect.all
                    [ \_ -> Expect.equal True (Match.isOver m2)
                    , \_ -> Expect.equal [ True, False ] (aliveFlags m2)
                    , \_ -> Expect.equal (Just 0) (Match.winner m2)
                    ]
                    ()
        , test "5 seats: scripted outs leave one alive → over" <|
            \_ ->
                let
                    -- Each seat starts with one normal card; play around until four empty out.
                    -- After 4 plays: seats 0..3 have empty decks → out; seat4 still has card → over.
                    m0 =
                        layout5
                            [ card 1 "4" "♠" ]
                            [ card 2 "5" "♥" ]
                            [ card 3 "6" "♦" ]
                            [ card 4 "7" "♣" ]
                            [ card 5 "8" "♠", card 6 "9" "♥" ]

                    m =
                        List.foldl (\_ acc -> Match.apply Step acc) m0 (List.range 1 4)
                in
                Expect.all
                    [ \_ -> Expect.equal True (Match.isOver m)
                    , \_ -> Expect.equal [ False, False, False, False, True ] (aliveFlags m)
                    , \_ -> Expect.equal (Just 4) (Match.winner m)
                    ]
                    ()
        , test "claim owner with empty hand stays alive until claim resolves" <|
            \_ ->
                let
                    -- seat0 plays A (last card); protected while claim.o / pend.o; take restores cards
                    -- seat1 keeps a spare so the Match does not end on payer-empty checkOut
                    m0 =
                        layout2
                            [ card 1 "A" "♠" ]
                            [ card 2 "4" "♥", card 3 "5" "♦" ]

                    afterA =
                        Match.apply Step m0

                    afterPay =
                        Match.apply Step afterA

                    afterTake =
                        Match.apply Step afterPay
                in
                Expect.all
                    [ \_ -> Expect.equal True (Match.seatAlive afterA 0)
                    , \_ -> Expect.equal False (Match.isOver afterA)
                    , \_ -> Expect.equal True (Match.seatAlive afterPay 0)
                    , \_ -> Expect.equal True (Match.seatAlive afterTake 0)
                    , \_ -> Expect.equal False (Match.isOver afterTake)
                    , \_ -> Expect.equal [ 2, 1 ] (seatCounts afterTake)
                    ]
                    ()
        , test "payer emptying on last payment can end Match before take" <|
            \_ ->
                let
                    m0 =
                        layout2
                            [ card 1 "A" "♠", card 3 "7" "♣" ]
                            [ card 2 "4" "♥" ]

                    afterPay =
                        Match.apply Step (Match.apply Step m0)
                in
                Expect.all
                    [ \_ -> Expect.equal True (Match.isOver afterPay)
                    , \_ -> Expect.equal (Just 0) (Match.pendOwner afterPay)
                    , \_ -> Expect.equal 2 (List.length (Match.center afterPay))
                    , \_ -> Expect.equal (Just 0) (Match.winner afterPay)
                    ]
                    ()
        ]



-- Helpers


card : Int -> String -> String -> Card
card id rank suit =
    { id = id, rank = rank, suit = suit, special = False }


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


layout5 : List Card -> List Card -> List Card -> List Card -> List Card -> Match.Match
layout5 a b c d e =
    Match.fromLayout
        { seats =
            [ { name = "A", cards = a, cpu = False }
            , { name = "B", cards = b, cpu = False }
            , { name = "C", cards = c, cpu = False }
            , { name = "D", cards = d, cpu = False }
            , { name = "E", cards = e, cpu = False }
            ]
        , center = []
        , next = 0
        , timerSet = 600
        , discardX = 2
        }


seatCounts : Match.Match -> List Int
seatCounts m =
    Match.seats m |> List.map (\s -> List.length s.deck)


aliveFlags : Match.Match -> List Bool
aliveFlags m =
    Match.seats m |> List.map .alive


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
