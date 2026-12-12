module Page.Table.LocalTest exposing (tests)

import Domain.Match as Match
import Domain.Match.Types exposing (Action(..), Answer(..), Phase(..), Prompt(..), RegStage(..))
import Expect
import Fx.Overlay as Overlay
import Page.Table.Local as Table
import Settings
import Test exposing (Test, describe, test)


tests : Test
tests =
    describe "Page.Table.Local seam"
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

                    ( model, effects ) =
                        Table.begin cfg 42
                in
                Expect.all
                    [ \_ -> Expect.equal 5 (List.length (Match.seats model.match))
                    , \_ -> Expect.equal False model.paused
                    , \_ -> Expect.equal Nothing model.afkLeft
                    , \_ -> Expect.equal Nothing model.winnerName
                    , \_ -> Expect.equal Overlay.emptyOverlay model.fxOverlay
                    , \_ -> Expect.equal (toFloat (Match.timerSet model.match)) model.tLeft
                    , \_ -> Expect.equal 1 model.scheduleId
                    , \_ -> Expect.equal (Just 900) model.scheduleLeft
                    , \_ ->
                        Expect.equal
                            [ Table.Schedule 1 900 ]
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
                    model0 =
                        playing cpuOnTurn 3

                    ( model1, effects ) =
                        Table.step (Table.Scheduled 3) baseConfig model0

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
                    [ \_ -> Expect.notEqual (Match.center model0.match) (Match.center model1.match)
                    , \_ -> Expect.equal 4 model1.scheduleId
                    , \_ -> Expect.equal True hasSchedule
                    , \_ -> Expect.equal Nothing model1.afkLeft
                    ]
                    ()
        , test "human seat without auto begins wait + AFK (no Schedule)" <|
            \_ ->
                let
                    model0 =
                        playing humanOnTurn 2

                    ( model1, effects ) =
                        Table.step (Table.Scheduled 2) baseConfig model0
                in
                Expect.all
                    [ \_ -> Expect.equal True (Match.isWaiting model1.match)
                    , \_ -> Expect.equal (Just (toFloat Match.afkMs)) model1.afkLeft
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
                    model0 =
                        let
                            m =
                                playing (Match.beginWait humanOnTurn) 5
                        in
                        { m | afkLeft = Just (toFloat Match.afkMs) }

                    ( model1, effects ) =
                        Table.step Table.HumanTap baseConfig model0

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
                    [ \_ -> Expect.equal False (Match.isWaiting model1.match)
                    , \_ -> Expect.equal Nothing model1.afkLeft
                    , \_ -> Expect.equal True hasSchedule
                    ]
                    ()
        , test "ignored when not waiting" <|
            \_ ->
                let
                    model0 =
                        playing humanOnTurn 0

                    ( model1, effects ) =
                        Table.step Table.HumanTap baseConfig model0
                in
                Expect.all
                    [ \_ -> Expect.equal [] effects
                    , \_ -> Expect.equal model0.scheduleId model1.scheduleId
                    ]
                    ()
        ]


fxTests : Test
fxTests =
    describe "after FX"
        [ test "slap Step emits Media and Schedule" <|
            \_ ->
                let
                    model0 =
                        playing cpuOnTurn 1

                    ( model1, effects ) =
                        Table.step (Table.Scheduled 1) baseConfig model0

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
                    , \_ -> Expect.equal 2 model1.scheduleId
                    ]
                    ()
        ]


clockTests : Test
clockTests =
    describe "Clock"
        [ test "timer expiry applies ExpireTimer and reschedules" <|
            \_ ->
                let
                    model0 =
                        let
                            m =
                                playing humanOnTurn 9
                        in
                        { m | tLeft = 0.05, afkLeft = Nothing }

                    ( model1, effects ) =
                        Table.step (Table.Clock 100) baseConfig model0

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
                    [ \_ -> Expect.equal True (Match.timerExpired model1.match || Match.phase model1.match /= Play)
                    , \_ -> Expect.equal 0 model1.tLeft
                    , \_ -> Expect.equal True hasSchedule
                    , \_ ->
                        Expect.equal True
                            (List.any ((==) "Tempo scaduto!") model1.log)
                    ]
                    ()
        , test "AFK wait expiry auto-steps" <|
            \_ ->
                let
                    model0 =
                        let
                            m =
                                playing (Match.beginWait humanOnTurn) 4
                        in
                        { m | afkLeft = Just 50 }

                    ( model1, _ ) =
                        Table.step (Table.Clock 100) baseConfig model0
                in
                Expect.all
                    [ \_ -> Expect.equal False (Match.isWaiting model1.match)
                    , \_ -> Expect.equal Nothing model1.afkLeft
                    , \_ ->
                        Expect.equal True
                            (List.any (String.contains "10 secondi finiti") model1.log)
                    ]
                    ()
        , test "Clock drains scheduleLeft and runs schedule" <|
            \_ ->
                let
                    model0 =
                        let
                            m =
                                playing cpuOnTurn 3
                        in
                        { m | scheduleLeft = Just 50 }

                    ( model1, effects ) =
                        Table.step (Table.Clock 100) baseConfig model0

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
                    [ \_ -> Expect.equal Nothing model1.scheduleLeft
                    , \_ -> Expect.equal True hasSchedule
                    ]
                    ()
        ]


answerResumeTests : Test
answerResumeTests =
    describe "Answer / Resume"
        [ test "Answer PickFromTarget advances Reg pick and reschedules" <|
            \_ ->
                let
                    model0 =
                        playing humanRgPrompt 7

                    ( model1, effects ) =
                        Table.step (Table.Answer (PickFromTarget 0)) baseConfig model0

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
                        case Match.prompt model1.match of
                            Just (Regolamento r) ->
                                Expect.equal RegPlay r.stage

                            _ ->
                                Expect.fail "expected RegPlay after pick"
                    , \_ -> Expect.equal 8 model1.scheduleId
                    , \_ -> Expect.equal True hasSchedule
                    , \_ -> Expect.equal Nothing model1.afkLeft
                    ]
                    ()
        , test "Resume from pause schedules 300ms" <|
            \_ ->
                let
                    model0 =
                        let
                            m =
                                playing humanOnTurn 11
                        in
                        { m | paused = True }

                    ( model1, effects ) =
                        Table.step (Table.Resume False) baseConfig model0
                in
                Expect.all
                    [ \_ -> Expect.equal False model1.paused
                    , \_ -> Expect.equal 12 model1.scheduleId
                    , \_ ->
                        Expect.equal True
                            (List.any
                                (\e ->
                                    case e of
                                        Table.Schedule 12 300 ->
                                            True

                                        _ ->
                                            False
                                )
                                effects
                            )
                    ]
                    ()
        , test "ClearFx clears overlay when gen matches" <|
            \_ ->
                let
                    model0 =
                        let
                            m =
                                playing humanOnTurn 0
                        in
                        { m
                            | fxGen = 3
                            , fxOverlay = { toast = Just { big = "X", sub = "" }, shout = Nothing, take = Nothing, jackpot = Nothing }
                        }

                    ( model1, effects ) =
                        Table.step (Table.ClearFx 3) baseConfig model0
                in
                Expect.all
                    [ \_ -> Expect.equal Overlay.emptyOverlay model1.fxOverlay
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
                    model0 =
                        let
                            m =
                                playing (Match.beginWait humanOnTurn) 5
                        in
                        { m | afkLeft = Just (toFloat Match.afkMs) }

                    cfg =
                        { baseConfig | autoForSeat = \_ -> True }

                    ( model1, effects ) =
                        Table.step Table.AutoKick cfg model0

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
                    [ \_ -> Expect.equal False (Match.isWaiting model1.match)
                    , \_ -> Expect.equal Nothing model1.afkLeft
                    , \_ -> Expect.equal True hasSchedule
                    ]
                    ()
        , test "no-op when autoForSeat is false" <|
            \_ ->
                let
                    model0 =
                        let
                            m =
                                playing (Match.beginWait humanOnTurn) 5
                        in
                        { m | afkLeft = Just (toFloat Match.afkMs) }

                    ( model1, effects ) =
                        Table.step Table.AutoKick baseConfig model0
                in
                Expect.all
                    [ \_ -> Expect.equal True (Match.isWaiting model1.match)
                    , \_ -> Expect.equal model0.afkLeft model1.afkLeft
                    , \_ -> Expect.equal [] effects
                    ]
                    ()
        ]



-- fixtures


baseConfig : Table.Config
baseConfig =
    { settings = Settings.defaults
    , autoForSeat = \_ -> False
    }


playing : Match.Match -> Int -> Table.Model
playing m scheduleId =
    let
        model =
            Table.withMatch m
    in
    { model | scheduleId = scheduleId }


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
    Match.apply Step (Match.apply Step (Match.apply Step m0))
