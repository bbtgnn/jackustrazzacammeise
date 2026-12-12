module LocalTable exposing (tests)

import Domain.Match as Match exposing (Answer(..), Phase(..), RegStage(..))
import Expect
import Local.Fx as Fx
import Local.Settings as Settings
import Local.Table as Table
import Test exposing (Test, describe, test)


tests : Test
tests =
    describe "Local.Table seam"
        [ beginTests
        , scheduleTests
        , humanTapTests
        , fxTests
        , clockTests
        , answerResumeTests
        , autoKickTests
        ]


beginTests : Test
beginTests =
    describe "begin"
        [ test "deals and schedules first step at 900ms" <|
            \_ ->
                let
                    cfg =
                        baseConfig

                    ( m, st, effects ) =
                        Table.begin cfg
                in
                Expect.all
                    [ \_ -> Expect.equal 5 (List.length (Match.seats m))
                    , \_ -> Expect.equal False st.paused
                    , \_ -> Expect.equal Nothing st.afkLeft
                    , \_ -> Expect.equal Nothing st.winnerName
                    , \_ -> Expect.equal Fx.emptyOverlay st.fxOverlay
                    , \_ -> Expect.equal (toFloat (Match.timerSet m)) st.tLeft
                    , \_ -> Expect.equal (cfg.scheduleId + 1) st.scheduleId
                    , \_ ->
                        Expect.equal
                            [ Table.Schedule (cfg.scheduleId + 1) 900 ]
                            effects
                    ]
                    ()
        ]


scheduleTests : Test
scheduleTests =
    describe "Scheduled"
        [ test "CPU seat Step advances and reschedules" <|
            \_ ->
                let
                    m0 =
                        cpuOnTurn

                    st0 =
                        { emptyPlaying | scheduleId = 3, tLeft = toFloat (Match.timerSet m0) }

                    cfg =
                        { baseConfig | scheduleId = 3, autoForSeat = \_ -> False }

                    ( m1, st1, effects ) =
                        Table.update (Table.Scheduled 3) cfg m0 st0

                    hasSchedule =
                        List.any
                            (\e ->
                                case e of
                                    Table.Schedule sid _ ->
                                        sid == 4

                                    _ ->
                                        False
                            )
                            effects
                in
                Expect.all
                    [ \_ -> Expect.notEqual (Match.center m0) (Match.center m1)
                    , \_ -> Expect.equal 4 st1.scheduleId
                    , \_ -> Expect.equal True hasSchedule
                    , \_ -> Expect.equal Nothing st1.afkLeft
                    ]
                    ()
        , test "human seat without auto begins wait + AFK (no Schedule)" <|
            \_ ->
                let
                    m0 =
                        humanOnTurn

                    st0 =
                        { emptyPlaying | scheduleId = 2, tLeft = toFloat (Match.timerSet m0) }

                    ( m1, st1, effects ) =
                        Table.update (Table.Scheduled 2) baseConfig m0 st0
                in
                Expect.all
                    [ \_ -> Expect.equal True (Match.isWaiting m1)
                    , \_ -> Expect.equal (Just (toFloat Match.afkMs)) st1.afkLeft
                    , \_ ->
                        Expect.equal False
                            (List.any
                                (\e ->
                                    case e of
                                        Table.Schedule _ _ ->
                                            True

                                        _ ->
                                            False
                                )
                                effects
                            )
                    ]
                    ()
        ]


humanTapTests : Test
humanTapTests =
    describe "HumanTap"
        [ test "while waiting applies Step and schedules" <|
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
                        Table.update Table.HumanTap baseConfig m0 st0

                    hasSchedule =
                        List.any
                            (\e ->
                                case e of
                                    Table.Schedule 6 _ ->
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
                    ]
                    ()
        , test "ignored when not waiting" <|
            \_ ->
                let
                    ( _, st1, effects ) =
                        Table.update Table.HumanTap baseConfig humanOnTurn emptyPlaying
                in
                Expect.all
                    [ \_ -> Expect.equal [] effects
                    , \_ -> Expect.equal emptyPlaying.scheduleId st1.scheduleId
                    ]
                    ()
        ]


fxTests : Test
fxTests =
    describe "after FX"
        [ test "slap Step emits Media and Schedule" <|
            \_ ->
                let
                    m0 =
                        cpuOnTurn

                    st0 =
                        { emptyPlaying | scheduleId = 1, tLeft = toFloat (Match.timerSet m0) }

                    ( _, st1, effects ) =
                        Table.update (Table.Scheduled 1) baseConfig m0 st0

                    hasMedia =
                        List.any
                            (\e ->
                                case e of
                                    Table.Media _ ->
                                        True

                                    _ ->
                                        False
                            )
                            effects

                    hasSchedule =
                        List.any
                            (\e ->
                                case e of
                                    Table.Schedule _ _ ->
                                        True

                                    _ ->
                                        False
                            )
                            effects
                in
                Expect.all
                    [ \_ -> Expect.equal True hasMedia
                    , \_ -> Expect.equal True hasSchedule
                    , \_ -> Expect.equal 2 st1.scheduleId
                    ]
                    ()
        ]


clockTests : Test
clockTests =
    describe "Clock"
        [ test "timer expiry applies ExpireTimer and reschedules" <|
            \_ ->
                let
                    m0 =
                        humanOnTurn

                    st0 =
                        { emptyPlaying | scheduleId = 9, tLeft = 0.05, afkLeft = Nothing }

                    ( m1, st1, effects ) =
                        Table.update (Table.Clock 100) baseConfig m0 st0

                    hasSchedule =
                        List.any
                            (\e ->
                                case e of
                                    Table.Schedule 10 _ ->
                                        True

                                    _ ->
                                        False
                            )
                            effects
                in
                Expect.all
                    [ \_ -> Expect.equal True (Match.timerExpired m1 || Match.phase m1 /= Match.Play)
                    , \_ -> Expect.equal 0 st1.tLeft
                    , \_ -> Expect.equal True hasSchedule
                    , \_ ->
                        Expect.equal True
                            (List.any ((==) "Tempo scaduto!") st1.log)
                    ]
                    ()
        , test "AFK wait expiry auto-steps" <|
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

                    ( m1, st1, _ ) =
                        Table.update (Table.Clock 100) baseConfig m0 st0
                in
                Expect.all
                    [ \_ -> Expect.equal False (Match.isWaiting m1)
                    , \_ -> Expect.equal Nothing st1.afkLeft
                    , \_ ->
                        Expect.equal True
                            (List.any (String.contains "10 secondi finiti") st1.log)
                    ]
                    ()
        ]


answerResumeTests : Test
answerResumeTests =
    describe "Answer / Resume"
        [ test "Answer PickFromTarget advances Reg pick and reschedules" <|
            \_ ->
                let
                    afterRg =
                        humanRgPrompt

                    st0 =
                        { emptyPlaying | scheduleId = 7, tLeft = toFloat (Match.timerSet afterRg) }

                    ( m1, st1, effects ) =
                        Table.update (Table.Answer (PickFromTarget 0)) baseConfig afterRg st0

                    hasSchedule =
                        List.any
                            (\e ->
                                case e of
                                    Table.Schedule 8 _ ->
                                        True

                                    _ ->
                                        False
                            )
                            effects
                in
                Expect.all
                    [ \_ ->
                        case Match.prompt m1 of
                            Just (Match.Regolamento r) ->
                                Expect.equal RegPlay r.stage

                            _ ->
                                Expect.fail "expected RegPlay after pick"
                    , \_ -> Expect.equal 8 st1.scheduleId
                    , \_ -> Expect.equal True hasSchedule
                    , \_ -> Expect.equal Nothing st1.afkLeft
                    ]
                    ()
        , test "Resume from pause schedules 300ms" <|
            \_ ->
                let
                    m0 =
                        humanOnTurn

                    st0 =
                        { emptyPlaying | paused = True, scheduleId = 11 }

                    ( _, st1, effects ) =
                        Table.update (Table.Resume False) baseConfig m0 st0
                in
                Expect.all
                    [ \_ -> Expect.equal False st1.paused
                    , \_ -> Expect.equal 12 st1.scheduleId
                    , \_ -> Expect.equal [ Table.Schedule 12 300 ] effects
                    ]
                    ()
        , test "ClearFx clears overlay when gen matches" <|
            \_ ->
                let
                    st0 =
                        { emptyPlaying
                            | fxGen = 3
                            , fxOverlay = { toast = Just { big = "X", sub = "" }, shout = Nothing, take = Nothing, jackpot = Nothing }
                        }

                    ( _, st1, effects ) =
                        Table.update (Table.ClearFx 3) baseConfig humanOnTurn st0
                in
                Expect.all
                    [ \_ -> Expect.equal Fx.emptyOverlay st1.fxOverlay
                    , \_ -> Expect.equal [] effects
                    ]
                    ()
        ]


autoKickTests : Test
autoKickTests =
    describe "AutoKick"
        [ test "while waiting applies Step and schedules" <|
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
                        Table.update Table.AutoKick cfg m0 st0

                    hasSchedule =
                        List.any
                            (\e ->
                                case e of
                                    Table.Schedule 6 _ ->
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
                    ]
                    ()
        , test "no-op when autoForSeat is false" <|
            \_ ->
                let
                    m0 =
                        Match.beginWait humanOnTurn

                    st0 =
                        { emptyPlaying | scheduleId = 5, afkLeft = Just (toFloat Match.afkMs) }

                    ( m1, st1, effects ) =
                        Table.update Table.AutoKick baseConfig m0 st0
                in
                Expect.all
                    [ \_ -> Expect.equal True (Match.isWaiting m1)
                    , \_ -> Expect.equal st0.afkLeft st1.afkLeft
                    , \_ -> Expect.equal [] effects
                    ]
                    ()
        ]

-- fixtures


baseConfig : Table.Config
baseConfig =
    { settings = Settings.defaults
    , menuOpen = False
    , seed = 42
    , scheduleId = 7
    , fxGen = 0
    , autoForSeat = \_ -> False
    }


emptyPlaying : Table.State
emptyPlaying =
    Table.emptyState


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


{-| Human seat opens RG Prompt at pick (4 then 5 then RG).
-}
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
