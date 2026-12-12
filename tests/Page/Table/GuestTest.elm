module Page.Table.GuestTest exposing (tests)

import Expect
import Online.GuestMirror as Guest
import Online.Protocol as Protocol exposing (Snapshot)
import Page.Table.Guest as GuestTable
import Settings
import Test exposing (Test, describe, test)


tests : Test
tests =
    describe "Page.Table.Guest seam"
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
                case GuestTable.apply snap cfg GuestTable.emptyModel of
                    GuestTable.Applied model1 effects ->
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
                            [ \_ -> Expect.equal (Just snap) model1.guest.snap
                            , \_ -> Expect.equal True hasMedia
                            , \_ -> Expect.equal snap.lg model1.chrome.log
                            , \_ -> Expect.equal snap.tl model1.chrome.tLeft
                            , \_ -> Expect.equal False model1.chrome.paused
                            ]
                            ()

                    other ->
                        Expect.fail ("expected Applied, got " ++ Debug.toString other)
        , test "Ignored when seq not advanced" <|
            \_ ->
                case Guest.applySt baseSnap Guest.init of
                    Guest.Accepted g0 ->
                        let
                            model0 =
                                let
                                    m =
                                        GuestTable.emptyModel
                                in
                                { m | guest = g0 }
                        in
                        Expect.equal GuestTable.Ignored
                            (GuestTable.apply baseSnap baseConfig model0)

                    _ ->
                        Expect.fail "setup Accepted failed"
        , test "Closed when Snapshot.closed" <|
            \_ ->
                Expect.equal GuestTable.Closed
                    (GuestTable.apply { baseSnap | closed = True } baseConfig GuestTable.emptyModel)
        ]


humanTapTests : Test
humanTapTests =
    describe "HumanTap"
        [ test "EmitAct Tap when it is my wait seat" <|
            \_ ->
                let
                    model0 =
                        let
                            m =
                                GuestTable.emptyModel
                        in
                        { m
                            | guest =
                                { ep = "ep1"
                                , seq = 3
                                , snap = Just baseSnap
                                , displayTl = 90
                                }
                        }

                    ( _, effects ) =
                        GuestTable.step GuestTable.HumanTap baseConfig model0
                in
                Expect.equal [ GuestTable.EmitAct (Protocol.Tap 3) ] effects
        , test "no EmitAct when not mine" <|
            \_ ->
                let
                    snap =
                        { baseSnap | w = 0 }

                    model0 =
                        let
                            m =
                                GuestTable.emptyModel
                        in
                        { m
                            | guest =
                                { ep = ""
                                , seq = 0
                                , snap = Just snap
                                , displayTl = 0
                                }
                        }

                    ( _, effects ) =
                        GuestTable.step GuestTable.HumanTap baseConfig model0
                in
                Expect.equal [] effects
        ]


clockTests : Test
clockTests =
    describe "Clock"
        [ test "ticks displayTl into chrome.tLeft" <|
            \_ ->
                let
                    model0 =
                        let
                            m =
                                GuestTable.emptyModel

                            chrome =
                                m.chrome
                        in
                        { m
                            | guest =
                                { ep = "ep1"
                                , seq = 3
                                , snap = Just baseSnap
                                , displayTl = 10
                                }
                            , chrome = { chrome | tLeft = 10 }
                        }

                    ( model1, effects ) =
                        GuestTable.step (GuestTable.Clock 2000) baseConfig model0
                in
                Expect.all
                    [ \_ -> Expect.equal 8 model1.guest.displayTl
                    , \_ -> Expect.equal 8 model1.chrome.tLeft
                    , \_ -> Expect.equal [] effects
                    ]
                    ()
        ]



-- fixtures


baseConfig : GuestTable.Config
baseConfig =
    { settings = Settings.defaults
    , me = Just "guest-peer"
    }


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
