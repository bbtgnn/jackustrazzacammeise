module OnlineHostTable exposing (tests)

import Domain.Match as Match exposing (Answer(..), Phase(..), RegStage(..))
import Expect
import Local.Fx as Fx
import Local.Settings as Settings
import Online.Host as Host
import Online.HostTable as HostTable
import Test exposing (Test, describe, test)


tests : Test
tests =
    describe "Online.HostTable seam"
        [ beginTests
        , scheduleTests
        , humanTapTests
        , fxBroadcastTests
        , clockTests
        , answerResumeTests
        , autoKickTests
        ]


beginTests : Test
beginTests =
    describe "begin"
        [ test "deals, schedules 900ms, and Broadcasts" <|
            \_ ->
                let
                    ( m, st, effects ) =
                        HostTable.begin baseConfig baseDeal
                in
                Expect.all
                    [ \_ -> Expect.equal 2 (List.length (Match.seats m))
                    , \_ -> Expect.equal False st.paused
                    , \_ -> Expect.equal Nothing st.afkLeft
                    , \_ -> Expect.equal Nothing st.winnerName
                    , \_ -> Expect.equal Fx.emptyOverlay st.fxOverlay
                    , \_ -> Expect.equal (toFloat (Match.timerSet m)) st.tLeft
                    , \_ -> Expect.equal (baseDeal.scheduleId + 1) st.scheduleId
                    , \_ -> Expect.equal 0 st.seq
                    , \_ -> Expect.equal 0 st.waitSeq
                    , \_ -> Expect.equal [] st.fxq
                    , \_ -> Expect.equal True (String.startsWith "e" st.episode)
                    , \_ ->
                        Expect.equal
                            [ HostTable.Schedule (baseDeal.scheduleId + 1) 900
                            , HostTable.Broadcast
                            ]
                            effects
                    ]
                    ()
        ]


scheduleTests : Test
scheduleTests =
    describe "Scheduled"
        [ test "CPU seat Step advances, reschedules, Broadcasts" <|
            \_ ->
                let
                    m0 =
                        cpuOnTurn

                    st0 =
                        { emptyPlaying | scheduleId = 3, tLeft = toFloat (Match.timerSet m0) }

                    ( m1, st1, effects ) =
                        HostTable.update (HostTable.Scheduled 3) baseConfig m0 st0

                    hasSchedule =
                        List.any
                            (\e ->
                                case e of
                                    HostTable.Schedule sid _ ->
                                        sid == 4

                                    _ ->
                                        False
                            )
                            effects

                    hasBroadcast =
                        List.member HostTable.Broadcast effects
                in
                Expect.all
                    [ \_ -> Expect.notEqual (Match.center m0) (Match.center m1)
                    , \_ -> Expect.equal 4 st1.scheduleId
                    , \_ -> Expect.equal True hasSchedule
                    , \_ -> Expect.equal True hasBroadcast
                    , \_ -> Expect.equal Nothing st1.afkLeft
                    ]
                    ()
        , test "human seat without auto begins wait + waitSeq + Broadcast" <|
            \_ ->
                let
                    m0 =
                        humanOnTurn

                    st0 =
                        { emptyPlaying | scheduleId = 2, tLeft = toFloat (Match.timerSet m0), seq = 5 }

                    ( m1, st1, effects ) =
                        HostTable.update (HostTable.Scheduled 2) baseConfig m0 st0
                in
                Expect.all
                    [ \_ -> Expect.equal True (Match.isWaiting m1)
                    , \_ -> Expect.equal (Just (toFloat Match.afkMs)) st1.afkLeft
                    , \_ -> Expect.equal 6 st1.waitSeq
                    , \_ -> Expect.equal [ HostTable.Broadcast ] effects
                    ]
                    ()
        ]


humanTapTests : Test
humanTapTests =
    describe "HumanTap"
        [ test "while waiting applies Step, schedules, Broadcasts" <|
            \_ ->
                let
                    m0 =
                        Match.beginWait humanOnTurn

                    st0 =
                        { emptyPlaying
                            | scheduleId = 5
                            , tLeft = toFloat (Match.timerSet m0)
                            , afkLeft = Just (toFloat Match.afkMs)
                        }

                    ( m1, st1, effects ) =
                        HostTable.update HostTable.HumanTap baseConfig m0 st0

                    hasSchedule =
                        List.any
                            (\e ->
                                case e of
                                    HostTable.Schedule 6 _ ->
                                        True

                                    _ ->
                                        False
                            )
                            effects
                in
                Expect.all
                    [ \_ -> Expect.equal False (Match.isWaiting m1)
                    , \_ -> Expect.equal Nothing st1.afkLeft
                    , \_ -> Expect.equal True hasSchedule
                    , \_ -> Expect.equal True (List.member HostTable.Broadcast effects)
                    ]
                    ()
        ]


fxBroadcastTests : Test
fxBroadcastTests =
    describe "after FX + Broadcast"
        [ test "slap Step emits Media, Schedule, Broadcast and queues fxq" <|
            \_ ->
                let
                    m0 =
                        cpuOnTurn

                    st0 =
                        { emptyPlaying | scheduleId = 1, tLeft = toFloat (Match.timerSet m0) }

                    ( _, st1, effects ) =
                        HostTable.update (HostTable.Scheduled 1) baseConfig m0 st0

                    hasMedia =
                        List.any
                            (\e ->
                                case e of
                                    HostTable.Media _ ->
                                        True

                                    _ ->
                                        False
                            )
                            effects
                in
                Expect.all
                    [ \_ -> Expect.equal True hasMedia
                    , \_ -> Expect.equal True (List.member HostTable.Broadcast effects)
                    , \_ -> Expect.equal False (List.isEmpty st1.fxq)
                    , \_ -> Expect.equal 2 st1.scheduleId
                    ]
                    ()
        ]


clockTests : Test
clockTests =
    describe "Clock"
        [ test "timer expiry applies ExpireTimer, reschedules, Broadcasts" <|
            \_ ->
                let
                    m0 =
                        humanOnTurn

                    st0 =
                        { emptyPlaying | scheduleId = 9, tLeft = 0.05, afkLeft = Nothing }

                    ( m1, st1, effects ) =
                        HostTable.update (HostTable.Clock 100) baseConfig m0 st0
                in
                Expect.all
                    [ \_ -> Expect.equal True (Match.timerExpired m1 || Match.phase m1 /= Match.Play)
                    , \_ -> Expect.equal 0 st1.tLeft
                    , \_ -> Expect.equal True (List.member HostTable.Broadcast effects)
                    , \_ ->
                        Expect.equal True
                            (List.any ((==) "Tempo scaduto!") st1.log)
                    ]
                    ()
        , test "AFK wait expiry auto-steps and Broadcasts" <|
            \_ ->
                let
                    m0 =
                        Match.beginWait humanOnTurn

                    st0 =
                        { emptyPlaying
                            | scheduleId = 4
                            , tLeft = toFloat (Match.timerSet m0)
                            , afkLeft = Just 50
                        }

                    ( m1, st1, effects ) =
                        HostTable.update (HostTable.Clock 100) baseConfig m0 st0
                in
                Expect.all
                    [ \_ -> Expect.equal False (Match.isWaiting m1)
                    , \_ -> Expect.equal Nothing st1.afkLeft
                    , \_ -> Expect.equal True (List.member HostTable.Broadcast effects)
                    ]
                    ()
        ]


answerResumeTests : Test
answerResumeTests =
    describe "Answer / Resume / Pause"
        [ test "Answer advances Reg pick, Broadcasts" <|
            \_ ->
                let
                    afterRg =
                        humanRgPrompt

                    st0 =
                        { emptyPlaying | scheduleId = 7, tLeft = toFloat (Match.timerSet afterRg) }

                    ( m1, st1, effects ) =
                        HostTable.update (HostTable.Answer (PickFromTarget 0)) baseConfig afterRg st0
                in
                Expect.all
                    [ \_ ->
                        case Match.prompt m1 of
                            Just (Match.Regolamento r) ->
                                Expect.equal RegPlay r.stage

                            _ ->
                                Expect.fail "expected RegPlay after pick"
                    , \_ -> Expect.equal 8 st1.scheduleId
                    , \_ -> Expect.equal True (List.member HostTable.Broadcast effects)
                    ]
                    ()
        , test "Resume from pause schedules 300ms + Broadcast" <|
            \_ ->
                let
                    m0 =
                        humanOnTurn

                    st0 =
                        { emptyPlaying | paused = True, scheduleId = 11, pauseSeat = 0 }

                    ( _, st1, effects ) =
                        HostTable.update (HostTable.Resume False) baseConfig m0 st0
                in
                Expect.all
                    [ \_ -> Expect.equal False st1.paused
                    , \_ -> Expect.equal -1 st1.pauseSeat
                    , \_ -> Expect.equal 12 st1.scheduleId
                    , \_ ->
                        Expect.equal
                            [ HostTable.Schedule 12 300, HostTable.Broadcast ]
                            effects
                    ]
                    ()
        , test "Pause sets paused + AFK + Broadcast" <|
            \_ ->
                let
                    ( _, st1, effects ) =
                        HostTable.update (HostTable.Pause { pauseSeat = 1 }) baseConfig humanOnTurn emptyPlaying
                in
                Expect.all
                    [ \_ -> Expect.equal True st1.paused
                    , \_ -> Expect.equal 1 st1.pauseSeat
                    , \_ -> Expect.equal (Just (toFloat Match.afkMs)) st1.afkLeft
                    , \_ -> Expect.equal [ HostTable.Broadcast ] effects
                    ]
                    ()
        ]


autoKickTests : Test
autoKickTests =
    describe "AutoKick"
        [ test "while waiting applies Step and Broadcasts" <|
            \_ ->
                let
                    m0 =
                        Match.beginWait humanOnTurn

                    st0 =
                        { emptyPlaying
                            | scheduleId = 5
                            , tLeft = toFloat (Match.timerSet m0)
                            , afkLeft = Just (toFloat Match.afkMs)
                        }

                    cfg =
                        { baseConfig | autoForSeat = \_ -> True }

                    ( m1, st1, effects ) =
                        HostTable.update HostTable.AutoKick cfg m0 st0
                in
                Expect.all
                    [ \_ -> Expect.equal False (Match.isWaiting m1)
                    , \_ -> Expect.equal Nothing st1.afkLeft
                    , \_ -> Expect.equal True (List.member HostTable.Broadcast effects)
                    ]
                    ()
        ]



-- fixtures


baseConfig : HostTable.Config
baseConfig =
    { settings = Settings.defaults
    , menuOpen = False
    , bindings =
        [ { peer = Just "host", away = False, auto = False }
        , { peer = Nothing, away = False, auto = False }
        ]
    , autoForSeat = \_ -> False
    }


baseDeal :
    { plans : List Host.SeatPlan
    , seed : Int
    , minSeconds : Maybe Int
    , scheduleId : Int
    , fxGen : Int
    }
baseDeal =
    { plans =
        [ { name = "Host", cpu = False, peer = Just "host" }
        , { name = "CPU", cpu = True, peer = Nothing }
        ]
    , seed = 42
    , minSeconds = Settings.defaults.min
    , scheduleId = 7
    , fxGen = 0
    }


emptyPlaying : HostTable.State
emptyPlaying =
    HostTable.emptyState


card : Int -> String -> String -> Bool -> Match.Card
card id rank suit special =
    { id = id, rank = rank, suit = suit, special = special }


humanOnTurn : Match.Match
humanOnTurn =
    Match.fromLayout
        { seats =
            [ { name = "Tu", cards = [ card 1 "5" "♠" False, card 2 "6" "♠" False ], cpu = False }
            , { name = "CPU", cards = [ card 3 "7" "♥" False, card 4 "8" "♥" False ], cpu = True }
            ]
        , center = [ card 9 "4" "♦" False ]
        , next = 0
        , timerSet = 480
        , discardX = 2
        }


cpuOnTurn : Match.Match
cpuOnTurn =
    Match.fromLayout
        { seats =
            [ { name = "Tu", cards = [ card 1 "5" "♠" False, card 2 "6" "♠" False ], cpu = False }
            , { name = "CPU", cards = [ card 3 "7" "♥" False, card 4 "8" "♥" False ], cpu = True }
            ]
        , center = [ card 9 "4" "♦" False ]
        , next = 1
        , timerSet = 480
        , discardX = 2
        }


humanRgPrompt : Match.Match
humanRgPrompt =
    let
        m0 =
            Match.fromLayout
                { seats =
                    [ { name = "Tu", cards = [ card 1 "4" "♠" False, card 10 "RG" "" False, card 20 "8" "♠" False ], cpu = False }
                    , { name = "CPU", cards = [ card 2 "5" "♥" False, card 3 "A" "♣" False, card 4 "6" "♦" False ], cpu = True }
                    ]
                , center = []
                , next = 0
                , timerSet = 480
                , discardX = 2
                }
    in
    Match.apply Match.Step (Match.apply Match.Step (Match.apply Match.Step m0))
