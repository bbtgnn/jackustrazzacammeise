module OnlineGuestTable exposing (tests)

import Expect
import Local.Settings as Settings
import Online.Guest as Guest
import Online.GuestTable as GuestTable
import Online.Protocol as Protocol exposing (Snapshot)
import Test exposing (Test, describe, test)


tests : Test
tests =
    describe "Online.GuestTable seam"
        [ applyTests
        , humanTapTests
        , clockTests
        ]


applyTests : Test
applyTests =
    describe "apply"
        [ test "Accepted Snapshot folds Media when fx present" <|
            \_ ->
                let
                    snap =
                        { baseSnap
                            | fx = [ Protocol.Sfx "slap", Protocol.Toast "Presa!" "" ]
                        }

                    cfg =
                        baseConfig
                in
                case GuestTable.apply snap cfg Guest.init emptyState of
                    GuestTable.Applied g1 st1 effects ->
                        let
                            hasMedia =
                                List.any
                                    (\e ->
                                        case e of
                                            GuestTable.Media _ ->
                                                True

                                            _ ->
                                                False
                                    )
                                    effects
                        in
                        Expect.all
                            [ \_ -> Expect.equal (Just snap) g1.snap
                            , \_ -> Expect.equal True hasMedia
                            , \_ -> Expect.equal snap.lg st1.log
                            , \_ -> Expect.equal snap.tl st1.tLeft
                            , \_ -> Expect.equal False st1.paused
                            ]
                            ()

                    other ->
                        Expect.fail ("expected Applied, got " ++ Debug.toString other)
        , test "Ignored when seq not advanced" <|
            \_ ->
                case Guest.applySt baseSnap Guest.init of
                    Guest.Accepted g0 ->
                        Expect.equal GuestTable.Ignored
                            (GuestTable.apply baseSnap baseConfig g0 emptyState)

                    _ ->
                        Expect.fail "setup Accepted failed"
        , test "Closed when Snapshot.closed" <|
            \_ ->
                Expect.equal GuestTable.Closed
                    (GuestTable.apply { baseSnap | closed = True } baseConfig Guest.init emptyState)
        ]


humanTapTests : Test
humanTapTests =
    describe "HumanTap"
        [ test "EmitAct Tap when it is my wait seat" <|
            \_ ->
                let
                    g0 =
                        { ep = "ep1"
                        , seq = 3
                        , snap = Just baseSnap
                        , displayTl = 90
                        }

                    ( _, _, effects ) =
                        GuestTable.update GuestTable.HumanTap baseConfig g0 emptyState
                in
                Expect.equal [ GuestTable.EmitAct (Protocol.Tap 3) ] effects
        , test "no EmitAct when not mine" <|
            \_ ->
                let
                    snap =
                        { baseSnap | w = 0 }

                    g0 =
                        { ep = ""
                        , seq = 0
                        , snap = Just snap
                        , displayTl = 0
                        }

                    ( _, _, effects ) =
                        GuestTable.update GuestTable.HumanTap baseConfig g0 emptyState
                in
                Expect.equal [] effects
        ]


clockTests : Test
clockTests =
    describe "Clock"
        [ test "ticks displayTl into State.tLeft" <|
            \_ ->
                let
                    g0 =
                        { ep = "ep1"
                        , seq = 3
                        , snap = Just baseSnap
                        , displayTl = 10
                        }

                    st0 =
                        { emptyState | tLeft = 10 }

                    ( g1, st1, effects ) =
                        GuestTable.update (GuestTable.Clock 2000) baseConfig g0 st0
                in
                Expect.all
                    [ \_ -> Expect.equal 8 g1.displayTl
                    , \_ -> Expect.equal 8 st1.tLeft
                    , \_ -> Expect.equal [] effects
                    ]
                    ()
        ]



-- fixtures


baseConfig : GuestTable.Config
baseConfig =
    { settings = Settings.defaults
    , menuOpen = False
    , me = Just "guest-peer"
    }


emptyState : GuestTable.State
emptyState =
    GuestTable.emptyState


baseSnap : Snapshot
baseSnap =
    { closed = False
    , e = "ep1"
    , s = 3
    , tk = "norm"
    , pl =
        [ { n = "Host", c = 10, cpu = False, pe = Just "host-peer", au = False }
        , { n = "Ospite", c = 9, cpu = False, pe = Just "guest-peer", au = False }
        ]
    , top = [ { id = 1, r = "A", suit = "♠", sp = False } ]
    , cn = 1
    , bu = 0
    , cl = ""
    , hot = False
    , bd = []
    , lg = [ "inizio" ]
    , tu = 0
    , w = 1
    , ws = "Tocca"
    , tl = 90
    , x = 1
    , te = False
    , ph = "play"
    , ov = False
    , pa = False
    , pz = ""
    , pi = -1
    , md = False
    , pr = Nothing
    , cd = Nothing
    , go = Nothing
    , fx = []
    }
