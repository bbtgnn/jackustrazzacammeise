module Page.Table.HostTest exposing (tests)

import Domain.Match as Match
import Domain.Match.Types exposing (Action(..), Answer(..), Phase(..), Prompt(..), RegStage(..))
import Expect
import Fx.Overlay as Overlay
import Online.HostRules as Host
import Online.Presence as OnlinePresence
import Page.Table.Host as HostTable
import Page.Table.Pacing as Pacing
import Settings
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
                        HostTable.begin baseConfig baseDeal idlePresence baseBindings 0

                    p =
                        model.pacing
                in
                Expect.all
                    [ \_ -> Expect.equal 2 (List.length (Match.seats p.match))
                    , \_ -> Expect.equal False p.paused
                    , \_ -> Expect.equal Nothing p.afkLeft
                    , \_ -> Expect.equal Nothing p.winnerName
                    , \_ -> Expect.equal Overlay.emptyOverlay p.fxOverlay
                    , \_ -> Expect.equal (toFloat (Match.timerSet p.match)) p.tLeft
                    , \_ -> Expect.equal (baseDeal.scheduleId + 1) p.scheduleId
                    , \_ -> Expect.equal 0 model.host.seq
                    , \_ -> Expect.equal 0 model.host.waitSeq
                    , \_ -> Expect.equal [] model.host.fxq
                    , \_ -> Expect.equal True (String.startsWith "e" model.host.episode)
                    , \_ ->
                        Expect.equal
                            [ HostTable.Pace (Pacing.Schedule (baseDeal.scheduleId + 1) 900)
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
                                    HostTable.Pace (Pacing.Schedule sid _) ->
                                        sid == 4

                                    _ ->
                                        False
                            )
                            effects

                    hasBroadcast =
                        List.member HostTable.Broadcast effects
                in
                Expect.all
                    [ \_ -> Expect.notEqual (Match.center model0.pacing.match) (Match.center model1.pacing.match)
                    , \_ -> Expect.equal 4 model1.pacing.scheduleId
                    , \_ -> Expect.equal True hasSchedule
                    , \_ -> Expect.equal True hasBroadcast
                    , \_ -> Expect.equal Nothing model1.pacing.afkLeft
                    ]
                    ()
        , test "human seat without auto begins wait + waitSeq + Broadcast" <|
            \_ ->
                let
                    model0 =
                        playing humanOnTurn 2
                            |> (\m ->
                                    let
                                        h =
                                            m.host
                                    in
                                    { m | host = { h | seq = 5 } }
                               )

                    ( model1, effects ) =
                        HostTable.step (HostTable.Scheduled 2) baseConfig model0
                in
                Expect.all
                    [ \_ -> Expect.equal True (Match.isWaiting model1.pacing.match)
                    , \_ -> Expect.equal (Just (toFloat Match.afkMs)) model1.pacing.afkLeft
                    , \_ -> Expect.equal 6 model1.host.waitSeq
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
                        setPacing (\p -> { p | afkLeft = Just (toFloat Match.afkMs) })
                            (playing (Match.beginWait humanOnTurn) 5)

                    ( model1, effects ) =
                        HostTable.step HostTable.HumanTap baseConfig model0

                    hasSchedule =
                        List.any
                            (\e ->
                                case e of
                                    HostTable.Pace (Pacing.Schedule 6 _) ->
                                        True

                                    _ ->
                                        False
                            )
                            effects
                in
                Expect.all
                    [ \_ -> Expect.equal False (Match.isWaiting model1.pacing.match)
                    , \_ -> Expect.equal Nothing model1.pacing.afkLeft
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
                                    HostTable.Pace (Pacing.Media _) ->
                                        True

                                    _ ->
                                        False
                            )
                            effects
                in
                Expect.all
                    [ \_ -> Expect.equal True hasMedia
                    , \_ -> Expect.equal True (List.member HostTable.Broadcast effects)
                    , \_ -> Expect.equal False (List.isEmpty model1.host.fxq)
                    , \_ -> Expect.equal 2 model1.pacing.scheduleId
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
                        setPacing (\p -> { p | tLeft = 0.05, afkLeft = Nothing })
                            (playing humanOnTurn 9)

                    ( model1, effects ) =
                        HostTable.step (HostTable.Clock 100) baseConfig model0
                in
                Expect.all
                    [ \_ -> Expect.equal True (Match.timerExpired model1.pacing.match || Match.phase model1.pacing.match /= Play)
                    , \_ -> Expect.equal 0 model1.pacing.tLeft
                    , \_ -> Expect.equal True (List.member HostTable.Broadcast effects)
                    , \_ ->
                        Expect.equal True
                            (List.any ((==) "Tempo scaduto!") model1.pacing.log)
                    ]
                    ()
        , test "AFK wait expiry auto-steps and Broadcasts" <|
            \_ ->
                let
                    model0 =
                        setPacing (\p -> { p | afkLeft = Just 50 })
                            (playing (Match.beginWait humanOnTurn) 4)

                    ( model1, effects ) =
                        HostTable.step (HostTable.Clock 100) baseConfig model0
                in
                Expect.all
                    [ \_ -> Expect.equal False (Match.isWaiting model1.pacing.match)
                    , \_ -> Expect.equal Nothing model1.pacing.afkLeft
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
                        case Match.prompt model1.pacing.match of
                            Just (Regolamento r) ->
                                Expect.equal RegPlay r.stage

                            _ ->
                                Expect.fail "expected RegPlay after pick"
                    , \_ -> Expect.equal 8 model1.pacing.scheduleId
                    , \_ -> Expect.equal True (List.member HostTable.Broadcast effects)
                    ]
                    ()
        , test "Resume from pause schedules 300ms + Broadcast" <|
            \_ ->
                let
                    model0 =
                        setPacing (\p -> { p | paused = True })
                            (playing humanOnTurn 11)
                            |> (\m ->
                                    let
                                        h =
                                            m.host
                                    in
                                    { m | host = { h | pauseSeat = 0 } }
                               )

                    ( model1, effects ) =
                        HostTable.step (HostTable.Resume False) baseConfig model0
                in
                Expect.all
                    [ \_ -> Expect.equal False model1.pacing.paused
                    , \_ -> Expect.equal -1 model1.host.pauseSeat
                    , \_ -> Expect.equal 12 model1.pacing.scheduleId
                    , \_ ->
                        Expect.equal
                            [ HostTable.Pace (Pacing.Schedule 12 300), HostTable.Broadcast ]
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
                    [ \_ -> Expect.equal True model1.pacing.paused
                    , \_ -> Expect.equal 1 model1.host.pauseSeat
                    , \_ -> Expect.equal (Just (toFloat Match.afkMs)) model1.pacing.afkLeft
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
                        setPacing (\p -> { p | afkLeft = Just (toFloat Match.afkMs) })
                            (playing (Match.beginWait humanOnTurn) 5)

                    cfg =
                        { baseConfig | autoForSeat = \_ -> True }

                    ( model1, effects ) =
                        HostTable.step HostTable.AutoKick cfg model0
                in
                Expect.all
                    [ \_ -> Expect.equal False (Match.isWaiting model1.pacing.match)
                    , \_ -> Expect.equal Nothing model1.pacing.afkLeft
                    , \_ -> Expect.equal True (List.member HostTable.Broadcast effects)
                    ]
                    ()
        ]



-- fixtures


idlePresence : OnlinePresence.Presence
idlePresence =
    OnlinePresence.idle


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


setPacing : (Pacing.State -> Pacing.State) -> HostTable.Model -> HostTable.Model
setPacing f model =
    { model | pacing = f model.pacing }


playing : Match.Match -> Int -> HostTable.Model
playing m sid =
    let
        model =
            HostTable.withMatch m
    in
    { model
        | pacing =
            let
                p =
                    model.pacing
            in
            { p
                | scheduleId = sid
                , tLeft = toFloat (Match.timerSet m)
            }
        , host =
            let
                h =
                    model.host
            in
            { h | bindings = baseBindings }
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
    Match.apply Step (Match.apply Step (Match.apply Step m0))
