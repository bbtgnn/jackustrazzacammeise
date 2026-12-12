module FxTest exposing (tests)

import Domain.Match as Match
import Domain.Match.Types exposing (Action(..))
import Expect
import Fx
import Fx.Media as Media
import Fx.Overlay as Overlay
import Fx.Timing as Timing
import Json.Decode as Decode
import Json.Encode as Encode
import Settings exposing (Speed(..))
import Test exposing (Test, describe, test)


tests : Test
tests =
    describe "Fx (+ Timing/Media/Overlay)"
        [ mediaCodecTests
        , soundGateTests
        , diffTests
        , overlayPolicyTests
        ]


mediaCodecTests : Test
mediaCodecTests =
    describe "media codec"
        [ test "sfx encodes {t,k}" <|
            \_ ->
                Media.encode (Fx.Sfx "slap")
                    |> Expect.equal
                        (Encode.object
                            [ ( "t", Encode.string "sfx" )
                            , ( "k", Encode.string "slap" )
                            ]
                        )
        , test "buzz encodes {t,ms} int" <|
            \_ ->
                Media.encode (Fx.Buzz (Fx.BuzzMs 60))
                    |> Expect.equal
                        (Encode.object
                            [ ( "t", Encode.string "buzz" )
                            , ( "ms", Encode.int 60 )
                            ]
                        )
        , test "buzz encodes {t,ms} pattern array" <|
            \_ ->
                Media.encode (Fx.Buzz (Fx.BuzzPattern [ 100, 60, 100 ]))
                    |> Expect.equal
                        (Encode.object
                            [ ( "t", Encode.string "buzz" )
                            , ( "ms", Encode.list Encode.int [ 100, 60, 100 ] )
                            ]
                        )
        , test "take encodes {t,o,n,big}" <|
            \_ ->
                Media.encode (Fx.Take { owner = 2, n = 7, big = 1 })
                    |> Expect.equal
                        (Encode.object
                            [ ( "t", Encode.string "take" )
                            , ( "o", Encode.int 2 )
                            , ( "n", Encode.int 7 )
                            , ( "big", Encode.int 1 )
                            ]
                        )
        , test "mediaCmds omits take and jackpot; Sfx jack still ports when present" <|
            \_ ->
                Expect.all
                    [ \_ ->
                        Media.mediaCmds [ Fx.Take { owner = 0, n = 3, big = 0 } ]
                            |> List.length
                            |> Expect.equal 0
                    , \_ ->
                        Media.mediaCmds [ Fx.Take { owner = 1, n = 5, big = 2 } ]
                            |> List.length
                            |> Expect.equal 0
                    , \_ ->
                        Media.mediaCmds
                            [ Fx.Sfx "take"
                            , Fx.Sfx "jack"
                            , Fx.Take { owner = 0, n = 5, big = 2 }
                            ]
                            |> Expect.equal
                                [ Encode.object
                                    [ ( "t", Encode.string "sfx" )
                                    , ( "k", Encode.string "take" )
                                    ]
                                , Encode.object
                                    [ ( "t", Encode.string "sfx" )
                                    , ( "k", Encode.string "jack" )
                                    ]
                                ]
                    ]
                    ()
        , test "toast / shout encode oracle-shaped payloads" <|
            \_ ->
                Expect.all
                    [ \_ ->
                        Media.encode (Fx.Toast { big = "Jolly!", sub = "Tu si prende tutto" })
                            |> Expect.equal
                                (Encode.object
                                    [ ( "t", Encode.string "toast" )
                                    , ( "b", Encode.string "Jolly!" )
                                    , ( "s", Encode.string "Tu si prende tutto" )
                                    ]
                                )
                    , \_ ->
                        Media.encode (Fx.Shout "papi")
                            |> Expect.equal
                                (Encode.object
                                    [ ( "t", Encode.string "shout" )
                                    , ( "w", Encode.string "papi" )
                                    ]
                                )
                    ]
                    ()
        , test "decode round-trips sfx / take / buzz / toast / shout" <|
            \_ ->
                let
                    samples =
                        [ Fx.Sfx "power"
                        , Fx.Buzz (Fx.BuzzMs 25)
                        , Fx.Buzz (Fx.BuzzPattern [ 100, 60, 100 ])
                        , Fx.Take { owner = 0, n = 3, big = 0 }
                        , Fx.Toast { big = "Asso a segno!", sub = "prende A" }
                        , Fx.Shout "culo"
                        ]
                in
                Expect.all
                    (List.map
                        (\fx _ ->
                            Decode.decodeValue Media.decoder (Media.encode fx)
                                |> Expect.equal (Ok fx)
                        )
                        samples
                    )
                    ()
        ]


soundGateTests : Test
soundGateTests =
    describe "sound gate"
        [ test "sound=False drops sfx and buzz, keeps toast/shout/take for visuals" <|
            \_ ->
                Media.gateSound False
                    [ Fx.Sfx "slap"
                    , Fx.Buzz (Fx.BuzzMs 60)
                    , Fx.Toast { big = "X", sub = "" }
                    , Fx.Shout "culo"
                    , Fx.Take { owner = 1, n = 2, big = 0 }
                    ]
                    |> Expect.equal
                        [ Fx.Toast { big = "X", sub = "" }
                        , Fx.Shout "culo"
                        , Fx.Take { owner = 1, n = 2, big = 0 }
                        ]
        , test "sound=False gated mediaCmds empty (visuals stay Elm-side)" <|
            \_ ->
                Media.gateSound False
                    [ Fx.Sfx "slap"
                    , Fx.Buzz (Fx.BuzzMs 60)
                    , Fx.Shout "papi"
                    , Fx.Take { owner = 0, n = 5, big = 2 }
                    ]
                    |> Media.mediaCmds
                    |> Expect.equal []
        , test "sound=True keeps sfx and buzz" <|
            \_ ->
                let
                    ev =
                        [ Fx.Sfx "slap", Fx.Buzz (Fx.BuzzMs 25) ]
                in
                Expect.equal ev (Media.gateSound True ev)
        , test "mediaCmds ports only sfx/buzz; omits toast/shout/take" <|
            \_ ->
                Expect.all
                    [ \_ ->
                        Media.mediaCmds
                            [ Fx.Toast { big = "Hi", sub = "" }
                            , Fx.Sfx "slap"
                            , Fx.Shout "mama"
                            , Fx.Take { owner = 0, n = 1, big = 0 }
                            , Fx.Buzz (Fx.BuzzMs 25)
                            ]
                            |> Expect.equal
                                [ Encode.object
                                    [ ( "t", Encode.string "sfx" )
                                    , ( "k", Encode.string "slap" )
                                    ]
                                , Encode.object
                                    [ ( "t", Encode.string "buzz" )
                                    , ( "ms", Encode.int 25 )
                                    ]
                                ]
                    , \_ ->
                        Media.mediaCmds
                            [ Fx.Take { owner = 0, n = 5, big = 2 }
                            , Fx.Sfx "jack"
                            ]
                            |> List.length
                            |> Expect.equal 1
                    ]
                    ()
        ]


diffTests : Test
diffTests =
    describe "Match before→after → List Fx"
        [ test "playing a normal card → slap sfx" <|
            \_ ->
                let
                    m0 =
                        layout2 [ card 1 "4" "♠" ] [ card 2 "5" "♥" ]

                    m1 =
                        Match.apply Step m0
                in
                Fx.diff m0 m1
                    |> hasKind (Fx.Sfx "slap")
                    |> Expect.equal True
        , test "Asso claim start → power sfx + buzz" <|
            \_ ->
                let
                    m0 =
                        layout2 [ card 1 "A" "♠", card 3 "7" "♣" ] [ card 2 "4" "♥", card 4 "8" "♦" ]

                    m1 =
                        Match.apply Step m0
                in
                Expect.all
                    [ \_ -> hasKind (Fx.Sfx "power") (Fx.diff m0 m1) |> Expect.equal True
                    , \_ -> hasBuzz 25 (Fx.diff m0 m1) |> Expect.equal True
                    ]
                    ()
        , test "K claim start → power + shout papi + sh_papi sfx" <|
            \_ ->
                let
                    m0 =
                        layout2 [ card 1 "K" "♠" ] [ card 2 "J" "♣" ]

                    m1 =
                        Match.apply Step m0

                    fx =
                        Fx.diff m0 m1
                in
                Expect.all
                    [ \_ -> hasKind (Fx.Sfx "power") fx |> Expect.equal True
                    , \_ -> hasKind (Fx.Shout "papi") fx |> Expect.equal True
                    , \_ -> hasKind (Fx.Sfx "sh_papi") fx |> Expect.equal True
                    ]
                    ()
        , test "claim resolves to pend → toast a segno" <|
            \_ ->
                let
                    m0 =
                        layout2 [ card 1 "A" "♠", card 3 "7" "♣" ] [ card 2 "4" "♥", card 4 "8" "♦" ]

                    afterA =
                        Match.apply Step m0

                    afterPay =
                        Match.apply Step afterA

                    fx =
                        Fx.diff afterA afterPay
                in
                Expect.all
                    [ \_ ->
                        List.any
                            (\e ->
                                case e of
                                    Fx.Toast t ->
                                        String.contains "Asso" t.big

                                    _ ->
                                        False
                            )
                            fx
                            |> Expect.equal True
                    , \_ -> Match.pendOwner afterPay |> Expect.equal (Just 0)
                    ]
                    ()
        , test "pend take → Take + Sfx take (Elm owns audio)" <|
            \_ ->
                let
                    m0 =
                        layout2 [ card 1 "A" "♠", card 3 "7" "♣" ] [ card 2 "4" "♥", card 4 "8" "♦" ]

                    afterPay =
                        Match.apply Step (Match.apply Step m0)

                    afterTake =
                        Match.apply Step afterPay

                    fx =
                        Fx.diff afterPay afterTake
                in
                Expect.all
                    [ \_ ->
                        List.any
                            (\e ->
                                case e of
                                    Fx.Take t ->
                                        t.owner == 0 && t.n == 2 && t.big == 0

                                    _ ->
                                        False
                            )
                            fx
                            |> Expect.equal True
                    , \_ -> hasKind (Fx.Sfx "take") fx |> Expect.equal True
                    , \_ -> hasKind (Fx.Sfx "jack") fx |> Expect.equal False
                    , \_ -> Match.center afterTake |> Expect.equal []
                    ]
                    ()
        , test "big take → Sfx take + Sfx jack" <|
            \_ ->
                let
                    -- Fat center (≥20 takeScore) then Asso claim → pend → take.
                    m0 =
                        Match.fromLayout
                            { seats =
                                [ { name = "A", cards = [ card 1 "A" "♠", card 3 "7" "♣" ], cpu = True }
                                , { name = "B", cards = [ card 2 "4" "♥", card 4 "8" "♦" ], cpu = True }
                                ]
                            , center =
                                [ card 30 "JK" ""
                                , card 31 "J" "♥"
                                , card 32 "K" "♠"
                                , card 33 "A" "♦"
                                , card 34 "2" "♣"
                                , card 35 "3" "♥"
                                , card 36 "5" "♠"
                                , card 37 "6" "♦"
                                , card 38 "7" "♣"
                                , card 39 "8" "♠"
                                , card 40 "9" "♥"
                                , card 41 "10" "♣"
                                ]
                            , next = 0
                            , timerSet = 480
                            , discardX = 2
                            }

                    afterPay =
                        Match.apply Step (Match.apply Step m0)

                    afterTake =
                        Match.apply Step afterPay

                    fx =
                        Fx.diff afterPay afterTake
                in
                Expect.all
                    [ \_ -> Match.pendOwner afterPay |> Expect.equal (Just 0)
                    , \_ ->
                        List.any
                            (\e ->
                                case e of
                                    Fx.Take t ->
                                        t.big > 0

                                    _ ->
                                        False
                            )
                            fx
                            |> Expect.equal True
                    , \_ -> hasKind (Fx.Sfx "take") fx |> Expect.equal True
                    , \_ -> hasKind (Fx.Sfx "jack") fx |> Expect.equal True
                    ]
                    ()
        , test "first-card jolly → shout culo + slap + sh_culo sfx" <|
            \_ ->
                let
                    m0 =
                        layout2 [ card 1 "JK" "" ] [ card 2 "5" "♥" ]

                    m1 =
                        Match.apply Step m0

                    fx =
                        Fx.diff m0 m1
                in
                Expect.all
                    [ \_ -> hasKind (Fx.Shout "culo") fx |> Expect.equal True
                    , \_ -> hasKind (Fx.Sfx "sh_culo") fx |> Expect.equal True
                    , \_ -> hasKind (Fx.Sfx "slap") fx |> Expect.equal True
                    ]
                    ()
        , test "tris burn → tris sfx + buzz + toast" <|
            \_ ->
                let
                    m0 =
                        Match.fromLayout
                            { seats =
                                [ { name = "A", cards = [ card 1 "5" "♠", card 4 "9" "♣" ], cpu = True }
                                , { name = "B", cards = [ card 2 "5" "♥", card 5 "8" "♣" ], cpu = True }
                                , { name = "C", cards = [ card 3 "5" "♦", card 6 "7" "♣" ], cpu = True }
                                ]
                            , center = []
                            , next = 0
                            , timerSet = 480
                            , discardX = 2
                            }

                    after2 =
                        Match.apply Step (Match.apply Step m0)

                    after3 =
                        Match.apply Step after2

                    fx =
                        Fx.diff after2 after3
                in
                Expect.all
                    [ \_ -> Match.trisCount after3 |> Expect.equal 1
                    , \_ -> hasKind (Fx.Sfx "tris") fx |> Expect.equal True
                    , \_ -> hasBuzz 80 fx |> Expect.equal True
                    , \_ ->
                        List.any
                            (\e ->
                                case e of
                                    Fx.Toast t ->
                                        String.contains "Tris" t.big

                                    _ ->
                                        False
                            )
                            fx
                            |> Expect.equal True
                    ]
                    ()
        , test "last opponent empties → out toast and eventually win" <|
            \_ ->
                let
                    m0 =
                        layout2 [ card 1 "4" "♠", card 3 "6" "♣" ] [ card 2 "5" "♥" ]

                    after0 =
                        Match.apply Step m0

                    after1 =
                        Match.apply Step after0

                    fx =
                        Fx.diff after0 after1
                in
                Expect.all
                    [ \_ -> Match.isOver after1 |> Expect.equal True
                    , \_ ->
                        Expect.equal True
                            (hasKind (Fx.Sfx "out") fx || hasKind (Fx.Sfx "win") fx)
                    ]
                    ()
        ]


overlayPolicyTests : Test
overlayPolicyTests =
    describe "overlay / motion policy"
        [ test "tk show/fly ms: slow 1800/1900, norm 1150/1300, fast 600/700" <|
            \_ ->
                Expect.all
                    [ \_ -> Timing.tkMs Slow |> Expect.equal { show = 1800, fly = 1900 }
                    , \_ -> Timing.tkMs Norm |> Expect.equal { show = 1150, fly = 1300 }
                    , \_ -> Timing.tkMs Fast |> Expect.equal { show = 600, fly = 700 }
                    ]
                    ()
        , test "reduced-motion skip set: fly/jackpot/sparks off; toast/shout stay" <|
            \_ ->
                Expect.all
                    [ \_ -> Timing.reducedMotionSkips "fly" |> Expect.equal True
                    , \_ -> Timing.reducedMotionSkips "jackpot" |> Expect.equal True
                    , \_ -> Timing.reducedMotionSkips "sparks" |> Expect.equal True
                    , \_ -> Timing.reducedMotionSkips "toast" |> Expect.equal False
                    , \_ -> Timing.reducedMotionSkips "shout" |> Expect.equal False
                    , \_ -> Timing.reducedMotionSkips "sfx" |> Expect.equal False
                    ]
                    ()
        , test "scheduleHold: take uses fly+400; toast uses show" <|
            \_ ->
                Expect.all
                    [ \_ ->
                        Timing.scheduleHold Norm [ Fx.Take { owner = 0, n = 3, big = 0 } ]
                            |> Expect.equal (1300 + 400)
                    , \_ ->
                        Timing.scheduleHold Norm [ Fx.Take { owner = 0, n = 3, big = 1 } ]
                            |> Expect.equal (1300 + 400 + 900)
                    , \_ ->
                        Timing.scheduleHold Norm [ Fx.Toast { big = "X", sub = "" } ]
                            |> Expect.equal 1150
                    , \_ ->
                        Timing.scheduleHold Fast [ Fx.Shout "culo" ]
                            |> Expect.equal 750
                    ]
                    ()
        , test "overlayFrom picks latest toast, shout, take; jackpot when big>0" <|
            \_ ->
                Expect.all
                    [ \_ ->
                        Overlay.overlayFrom
                            [ Fx.Sfx "slap"
                            , Fx.Toast { big = "One", sub = "a" }
                            , Fx.Shout "papi"
                            , Fx.Toast { big = "Two", sub = "b" }
                            , Fx.Take { owner = 1, n = 4, big = 0 }
                            ]
                            |> Expect.equal
                                { toast = Just { big = "Two", sub = "b" }
                                , shout = Just "papi"
                                , take = Just { owner = 1, n = 4, big = 0 }
                                , jackpot = Nothing
                                }
                    , \_ ->
                        Overlay.overlayFrom [ Fx.Take { owner = 0, n = 8, big = 2 } ]
                            |> Expect.equal
                                { toast = Nothing
                                , shout = Nothing
                                , take = Just { owner = 0, n = 8, big = 2 }
                                , jackpot = Just 2
                                }
                    ]
                    ()
        , test "jackpot/sparks particles gated by reduced-motion skip policy" <|
            \_ ->
                Expect.all
                    [ \_ -> Timing.jackpotParticlesEnabled False |> Expect.equal True
                    , \_ -> Timing.jackpotParticlesEnabled True |> Expect.equal False
                    , \_ -> Timing.sparksEnabled False |> Expect.equal True
                    , \_ -> Timing.sparksEnabled True |> Expect.equal False
                    ]
                    ()
        , test "shout spark colors/N match oracle; jackpot particle counts" <|
            \_ ->
                Expect.all
                    [ \_ ->
                        Timing.shoutSparkSpec "papi"
                            |> Expect.equal (Just { colors = [ "#ffe066", "#ffd23f", "#fff6c8" ], n = 24 })
                    , \_ ->
                        Timing.shoutSparkSpec "mama"
                            |> Expect.equal (Just { colors = [ "#ff6fae", "#ffb3d6", "#ffffff" ], n = 24 })
                    , \_ ->
                        Timing.shoutSparkSpec "dead"
                            |> Expect.equal (Just { colors = [ "#b8ff9a", "#6fdc5c", "#e8ffe0" ], n = 24 })
                    , \_ ->
                        Timing.shoutSparkSpec "culo"
                            |> Expect.equal (Just { colors = [ "#8dff7a", "#ffe066", "#ffffff" ], n = 14 })
                    , \_ ->
                        Timing.jackpotSparkSpec 1
                            |> Expect.equal
                                { colors =
                                    [ "#ffe066"
                                    , "#ff5c8a"
                                    , "#4fc3ff"
                                    , "#7ee081"
                                    , "#ffffff"
                                    , "#ff8a3d"
                                    , "#c77dff"
                                    , "#f4b63c"
                                    ]
                                , n = 36
                                }
                    , \_ ->
                        Timing.jackpotSparkSpec 2 |> (\s -> s.n) |> Expect.equal 70
                    ]
                    ()
        , test "seatPct: 2 seats me=0 → seat0 bottom, seat1 top" <|
            \_ ->
                let
                    s0 =
                        Timing.seatPct 2 0 0

                    s1 =
                        Timing.seatPct 2 0 1
                in
                Expect.all
                    [ \_ -> Expect.within (Expect.Absolute 0.01) 50 s0.x
                    , \_ -> Expect.within (Expect.Absolute 0.01) 90 s0.y
                    , \_ -> Expect.within (Expect.Absolute 0.01) 50 s1.x
                    , \_ -> Expect.within (Expect.Absolute 0.01) 10 s1.y
                    , \_ -> Timing.pilePct |> Expect.equal { x = 50, y = 50 }
                    ]
                    ()
        , test "takeFlyEnabled: reduced-motion + fly skip → no fly; +n/got still allowed" <|
            \_ ->
                Expect.all
                    [ \_ -> Timing.takeFlyEnabled False |> Expect.equal True
                    , \_ -> Timing.takeFlyEnabled True |> Expect.equal False
                    , \_ -> Timing.reducedMotionSkips "fly" |> Expect.equal True
                    ]
                    ()
        ]



-- helpers


card : Int -> String -> String -> Match.Card
card id rank suit =
    { id = id, rank = rank, suit = suit, special = False }


layout2 : List Match.Card -> List Match.Card -> Match.Match
layout2 a b =
    Match.fromLayout
        { seats =
            [ { name = "A", cards = a, cpu = True }
            , { name = "B", cards = b, cpu = True }
            ]
        , center = []
        , next = 0
        , timerSet = 480
        , discardX = 2
        }


hasKind : Fx.Fx -> List Fx.Fx -> Bool
hasKind target events =
    List.member target events


hasBuzz : Int -> List Fx.Fx -> Bool
hasBuzz ms events =
    List.any
        (\e ->
            case e of
                Fx.Buzz (Fx.BuzzMs n) ->
                    n == ms

                _ ->
                    False
        )
        events
