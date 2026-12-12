module Page.Table.PacingTest exposing (tests)

import Domain.Deal as Deal
import Domain.Match as Match
import Domain.Match.Types exposing (Action(..), Phase(..))
import Expect
import Page.Table.Pacing as Pacing
import Settings exposing (Speed(..))
import Test exposing (Test, describe, test)


tests : Test
tests =
    describe "Page.Table.Pacing pace gates"
        [ delayTests
        , needsTapTests
        , scheduleGateTests
        ]


delayTests : Test
delayTests =
    describe "delayMs"
        [ test "oracle play-phase bases: slow 950, norm 560, fast 240" <|
            \_ ->
                Expect.all
                    [ \_ -> Expect.equal 950 (Pacing.delayMs Slow Play)
                    , \_ -> Expect.equal 560 (Pacing.delayMs Norm Play)
                    , \_ -> Expect.equal 240 (Pacing.delayMs Fast Play)
                    ]
                    ()
        , test "non-play phases use ~45% of base (oracle)" <|
            \_ ->
                Expect.all
                    [ \_ -> Expect.equal 427 (Pacing.delayMs Slow Jack)
                    , \_ -> Expect.equal 252 (Pacing.delayMs Norm Timer)
                    , \_ -> Expect.equal 108 (Pacing.delayMs Fast Jack)
                    ]
                    ()
        ]


needsTapTests : Test
needsTapTests =
    describe "needsHumanTap"
        [ test "human seat on play with no pend/claim-expire → tap" <|
            \_ ->
                Expect.equal True (Pacing.needsHumanTap False humanOnTurn)
        , test "CPU seat does not need tap" <|
            \_ ->
                Expect.equal False (Pacing.needsHumanTap False cpuOnTurn)
        , test "autoplay skips human tap" <|
            \_ ->
                Expect.equal False (Pacing.needsHumanTap True humanOnTurn)
        , test "pend skips tap (auto resolve take)" <|
            \_ ->
                let
                    withPend =
                        Match.fromLayout
                            { seats =
                                [ { name = "Tu", cards = [ card 1 "JK" "" False ], cpu = False }
                                , { name = "CPU", cards = [ card 2 "5" "♠" False ], cpu = True }
                                ]
                            , center = [ card 9 "8" "♥" False ]
                            , next = 0
                            , timerSet = 480
                            , discardX = 2
                            }
                            |> Match.apply Step
                in
                Expect.equal False (Pacing.needsHumanTap False withPend)
        ]


scheduleGateTests : Test
scheduleGateTests =
    describe "canSchedule"
        [ test "blocks when paused or over" <|
            \_ ->
                Expect.all
                    [ \_ -> Expect.equal False (Pacing.canSchedule True False)
                    , \_ -> Expect.equal False (Pacing.canSchedule False True)
                    , \_ -> Expect.equal True (Pacing.canSchedule False False)
                    ]
                    ()
        ]


card : Int -> String -> String -> Bool -> Match.Card
card id rank suit special =
    { id = id, rank = rank, suit = suit, special = special }


humanCpuMatch : Match.Match
humanCpuMatch =
    Deal.startMatch
        { names = [ "Tu", "CPU" ]
        , cpus = [ False, True ]
        , dealer = 0
        , deck = Match.buildDeck
        , minSeconds = Nothing
        }


humanOnTurn : Match.Match
humanOnTurn =
    Deal.startMatch
        { names = [ "Tu", "CPU" ]
        , cpus = [ False, True ]
        , dealer = 1
        , deck = Match.buildDeck
        , minSeconds = Nothing
        }


cpuOnTurn : Match.Match
cpuOnTurn =
    humanCpuMatch
