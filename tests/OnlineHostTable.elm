module OnlineHostTable exposing (tests)

import Domain.Match as Match exposing (Answer(..), Phase(..), RegStage(..))
import Expect
import Local.Fx as Fx
import Local.Settings as Settings
import Online.Connection as Conn
import Online.Host as Host
import Page.Table.Host as HostTable
import Test exposing (Test, describe, test)


tests : Test
tests =
    describe "Page.Table.Host seam"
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
                    ( model, effects ) =
                        HostTable.begin baseConfig baseDeal idleSession baseBindings 0
                in
                Expect.all
                    [ \_ -> Expect.equal 2 (List.length (Match.seats model.match))
                    , \_ -> Expect.equal False model.paused
                    , \_ -> Expect.equal Nothing model.afkLeft
                    , \_ -> Expect.equal Nothing model.winnerName
                    , \_ -> Expect.equal Fx.emptyOverlay model.fxOverlay
                    , \_ -> Expect.equal (toFloat (Match.timerSet model.match)) model.tLeft
                    , \_ -> Expect.equal (baseDeal.scheduleId + 1) model.scheduleId
                    , \_ -> Expect.equal 0 model.seq
                    , \_ -> Expect.equal 0 model.waitSeq
                    , \_ -> Expect.equal [] model.fxq
                    , \_ -> Expect.equal True (String.startsWith "e" model.episode)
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
                    model0 =
                        playing cpuOnTurn 3

                    ( model1, effects ) =
                        HostTable.step (HostTable.Scheduled 3) baseConfig model0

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
                    [ \_ -> Expect.notEqual (Match.center model0.match) (Match.center model1.match)
                    , \_ -> Expect.equal 4 model1.scheduleId
                    , \_ -> Expect.equal True hasSchedule
                    , \_ -> Expect.equal True hasBroadcast
                    , \_ -> Expect.equal Nothing model1.afkLeft
                    ]
                    ()
        , test "human seat without auto begins wait + waitSeq + Broadcast" <|
            \_ ->
                let
                    model0 =
                        playing humanOnTurn 2
                            |> (\m -> { m | seq = 5 })

                    ( model1, effects ) =
                        HostTable.step (HostTable.Scheduled 2) baseConfig model0
                in
                Expect.all
                    [ \_ -> Expect.equal True (Match.isWaiting model1.match)
                    , \_ -> Expect.equal (Just (toFloat Match.afkMs)) model1.afkLeft
                    , \_ -> Expect.equal 6 model1.waitSeq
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
                    model0 =
                        playing (Match.beginWait humanOnTurn) 5
                            |> (\m -> { m | afkLeft = Just (toFloat Match.afkMs) })

                    ( model1, effects ) =
                        HostTable.step HostTable.HumanTap baseConfig model0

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
                    [ \_ -> Expect.equal False (Match.isWaiting model1.match)
                    , \_ -> Expect.equal Nothing model1.afkLeft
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
                    model0 =
                        playing cpuOnTurn 1

                    ( model1, effects ) =
                        HostTable.step (HostTable.Scheduled 1) baseConfig model0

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
                    , \_ -> Expect.equal False (List.isEmpty model1.fxq)
                    , \_ -> Expect.equal 2 model1.scheduleId
                    ]
                    ()
        ]


clockTests : Test
clockTests =
    describe "Clock"
        [ test "timer expiry applies ExpireTimer, reschedules, Broadcasts" <|
            \_ ->
                let
                    model0 =
                        playing humanOnTurn 9
                            |> (\m -> { m | tLeft = 0.05, afkLeft = Nothing })

                    ( model1, effects ) =
                        HostTable.step (HostTable.Clock 100) baseConfig model0
                in
                Expect.all
                    [ \_ -> Expect.equal True (Match.timerExpired model1.match || Match.phase model1.match /= Match.Play)
                    , \_ -> Expect.equal 0 model1.tLeft
                    , \_ -> Expect.equal True (List.member HostTable.Broadcast effects)
                    , \_ ->
                        Expect.equal True
                            (List.any ((==) "Tempo scaduto!") model1.log)
                    ]
                    ()
        , test "AFK wait expiry auto-steps and Broadcasts" <|
            \_ ->
                let
                    model0 =
                        playing (Match.beginWait humanOnTurn) 4
                            |> (\m -> { m | afkLeft = Just 50 })

                    ( model1, effects ) =
                        HostTable.step (HostTable.Clock 100) baseConfig model0
                in
                Expect.all
                    [ \_ -> Expect.equal False (Match.isWaiting model1.match)
                    , \_ -> Expect.equal Nothing model1.afkLeft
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
                    model0 =
                        playing humanRgPrompt 7

                    ( model1, effects ) =
                        HostTable.step (HostTable.Answer (PickFromTarget 0)) baseConfig model0
                in
                Expect.all
                    [ \_ ->
                        case Match.prompt model1.match of
                            Just (Match.Regolamento r) ->
                                Expect.equal RegPlay r.stage

                            _ ->
                                Expect.fail "expected RegPlay after pick"
                    , \_ -> Expect.equal 8 model1.scheduleId
                    , \_ -> Expect.equal True (List.member HostTable.Broadcast effects)
                    ]
                    ()
        , test "Resume from pause schedules 300ms + Broadcast" <|
            \_ ->
                let
                    model0 =
                        playing humanOnTurn 11
                            |> (\m -> { m | paused = True, pauseSeat = 0 })

                    ( model1, effects ) =
                        HostTable.step (HostTable.Resume False) baseConfig model0
                in
                Expect.all
                    [ \_ -> Expect.equal False model1.paused
                    , \_ -> Expect.equal -1 model1.pauseSeat
                    , \_ -> Expect.equal 12 model1.scheduleId
                    , \_ ->
                        Expect.equal
                            [ HostTable.Schedule 12 300, HostTable.Broadcast ]
                            effects
                    ]
                    ()
        , test "Pause sets paused + AFK + Broadcast" <|
            \_ ->
                let
                    ( model1, effects ) =
                        HostTable.step (HostTable.Pause { pauseSeat = 1 }) baseConfig (playing humanOnTurn 1)
                in
                Expect.all
                    [ \_ -> Expect.equal True model1.paused
                    , \_ -> Expect.equal 1 model1.pauseSeat
                    , \_ -> Expect.equal (Just (toFloat Match.afkMs)) model1.afkLeft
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
                    model0 =
                        playing (Match.beginWait humanOnTurn) 5
                            |> (\m -> { m | afkLeft = Just (toFloat Match.afkMs) })

                    cfg =
                        { baseConfig | autoForSeat = \_ -> True }

                    ( model1, effects ) =
                        HostTable.step HostTable.AutoKick cfg model0
                in
                Expect.all
                    [ \_ -> Expect.equal False (Match.isWaiting model1.match)
                    , \_ -> Expect.equal Nothing model1.afkLeft
                    , \_ -> Expect.equal True (List.member HostTable.Broadcast effects)
                    ]
                    ()
        ]



-- fixtures


idleSession : HostTable.Session
idleSession =
    { connection = Conn.idle
    , onlineCode = ""
    , onlineStatus = ""
    , hostRetries = 0
    , remoteHostId = Nothing
    , hostGoneArmed = False
    , hostGoneCheck = 0
    }


baseBindings : List Host.Binding
baseBindings =
    [ { peer = Just "host", away = False, auto = False }
    , { peer = Nothing, away = False, auto = False }
    ]


baseConfig : HostTable.Config
baseConfig =
    { settings = Settings.defaults
    , autoForSeat = \_ -> False
    }


baseDeal : HostTable.Deal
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


playing : Match.Match -> Int -> HostTable.Model
playing m sid =
    let
        model =
            HostTable.withMatch m
    in
    { model
        | scheduleId = sid
        , tLeft = toFloat (Match.timerSet m)
        , bindings = baseBindings
    }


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
