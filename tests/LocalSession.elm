module LocalSession exposing (tests)

import Domain.Match as Match exposing (Action(..), Phase(..))
import Expect
import Local.Session as Session
import Local.Settings exposing (Speed(..))
import Test exposing (Test, describe, test)


tests : Test
tests =
    describe "Local.Session pacing / deal helpers"
        [ delayTests
        , needsTapTests
        , scheduleGateTests
        , startMatchTests
        , formatTests
        , afkCopyTests
        ]


delayTests : Test
delayTests =
    describe "delayMs"
        [ test "oracle play-phase bases: slow 950, norm 560, fast 240" <|
            \_ ->
                Expect.all
                    [ \_ -> Expect.equal 950 (Session.delayMs Slow Play)
                    , \_ -> Expect.equal 560 (Session.delayMs Norm Play)
                    , \_ -> Expect.equal 240 (Session.delayMs Fast Play)
                    ]
                    ()
        , test "non-play phases use ~45% of base (oracle)" <|
            \_ ->
                Expect.all
                    [ \_ -> Expect.equal 427 (Session.delayMs Slow Jack)
                    , \_ -> Expect.equal 252 (Session.delayMs Norm Timer)
                    , \_ -> Expect.equal 108 (Session.delayMs Fast Jack)
                    ]
                    ()
        ]


needsTapTests : Test
needsTapTests =
    describe "needsHumanTap"
        [ test "human seat on play with no pend/claim-expire → tap" <|
            \_ ->
                Expect.equal True (Session.needsHumanTap False humanOnTurn)
        , test "CPU seat does not need tap" <|
            \_ ->
                Expect.equal False (Session.needsHumanTap False cpuOnTurn)
        , test "autoplay skips human tap" <|
            \_ ->
                Expect.equal False (Session.needsHumanTap True humanOnTurn)
        , test "pend skips tap (auto resolve take)" <|
            \_ ->
                let
                    m =
                        Match.apply Step humanCpuMatch
                in
                -- may or may not create pend; use layout with JK instead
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
                Expect.equal False (Session.needsHumanTap False withPend)
        ]


scheduleGateTests : Test
scheduleGateTests =
    describe "canSchedule"
        [ test "blocks when paused or over" <|
            \_ ->
                Expect.all
                    [ \_ -> Expect.equal False (Session.canSchedule True False)
                    , \_ -> Expect.equal False (Session.canSchedule False True)
                    , \_ -> Expect.equal True (Session.canSchedule False False)
                    ]
                    ()
        ]


startMatchTests : Test
startMatchTests =
    describe "startMatch"
        [ test "deals with cpu flags and dealer next seat" <|
            \_ ->
                let
                    m =
                        Session.startMatch
                            { names = [ "Tu", "Nico" ]
                            , cpus = [ False, True ]
                            , dealer = 0
                            , deck = Match.buildDeck
                            , minSeconds = Nothing
                            }

                    seats =
                        Match.seats m
                in
                Expect.all
                    [ \_ -> Expect.equal [ False, True ] (List.map .cpu seats)
                    , \_ -> Expect.equal [ "Tu", "Nico" ] (List.map .name seats)
                    , \_ -> Expect.equal 1 (Match.nextSeat m)
                    , \_ -> Expect.equal 480 (Match.timerSet m)
                    ]
                    ()
        , test "minSeconds override sets timerSet" <|
            \_ ->
                let
                    m =
                        Session.startMatch
                            { names = [ "A", "B" ]
                            , cpus = [ False, True ]
                            , dealer = 0
                            , deck = Match.buildDeck
                            , minSeconds = Just 12
                            }
                in
                Expect.equal 720 (Match.timerSet m)
        ]


formatTests : Test
formatTests =
    describe "format helpers"
        [ test "formatTimer mm:ss" <|
            \_ ->
                Expect.all
                    [ \_ -> Expect.equal "10:00" (Session.formatTimer 600)
                    , \_ -> Expect.equal "0:05" (Session.formatTimer 5)
                    , \_ -> Expect.equal "0:00" (Session.formatTimer 0)
                    ]
                    ()
        , test "claimBanner empty when calm play" <|
            \_ ->
                Expect.equal "" (Session.claimBanner humanCpuMatch)
        ]


afkCopyTests : Test
afkCopyTests =
    describe "AFK copy / fraction (oracle parity)"
        [ test "afkWaitLog names the waiting seat" <|
            \_ ->
                Expect.equal
                    "Tu: 10 secondi finiti, scarto automatico."
                    (Session.afkWaitLog "Tu")
        , test "afkPromptLog names the choosing seat" <|
            \_ ->
                Expect.equal
                    "Nico: 10 secondi finiti, scelta automatica."
                    (Session.afkPromptLog "Nico")
        , test "afkFraction is remaining/total clamped 0..1" <|
            \_ ->
                Expect.all
                    [ \_ -> Expect.within (Expect.Absolute 0.001) 1 (Session.afkFraction 10000 10000)
                    , \_ -> Expect.within (Expect.Absolute 0.001) 0.5 (Session.afkFraction 5000 10000)
                    , \_ -> Expect.within (Expect.Absolute 0.001) 0 (Session.afkFraction 0 10000)
                    , \_ -> Expect.within (Expect.Absolute 0.001) 0 (Session.afkFraction -100 10000)
                    ]
                    ()
        ]


-- fixtures


card : Int -> String -> String -> Bool -> Match.Card
card id rank suit special =
    { id = id, rank = rank, suit = suit, special = special }


humanCpuMatch : Match.Match
humanCpuMatch =
    Session.startMatch
        { names = [ "Tu", "CPU" ]
        , cpus = [ False, True ]
        , dealer = 0
        , deck = Match.buildDeck
        , minSeconds = Nothing
        }


{-| Dealer = CPU seat → next is human (0).
-}
humanOnTurn : Match.Match
humanOnTurn =
    Session.startMatch
        { names = [ "Tu", "CPU" ]
        , cpus = [ False, True ]
        , dealer = 1
        , deck = Match.buildDeck
        , minSeconds = Nothing
        }


{-| Dealer = human → next is CPU (1).
-}
cpuOnTurn : Match.Match
cpuOnTurn =
    humanCpuMatch
