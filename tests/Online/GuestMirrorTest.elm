module Online.GuestMirrorTest exposing (tests)

{-| Guest applySt: seq/e dedupe like oracle onSt; display-only tl; mine seat.
-}

import Expect
import Json.Decode as Decode
import Json.Encode as Encode
import Online.GuestMirror as Guest
import Online.Protocol as Protocol exposing (Action(..), Snapshot)
import Test exposing (Test, describe, test)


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


tests : Test
tests =
    describe "Online.GuestMirror (apply st / act emit / display tl)"
        [ applyStTests
        , mineTests
        , displayTlTests
        , encodeActTests
        ]


applyStTests : Test
applyStTests =
    describe "applySt (oracle onSt seq/e dedupe)"
        [ test "first open Snapshot is Accepted and stores snap" <|
            \_ ->
                case Guest.applySt baseSnap Guest.init of
                    Guest.Accepted g ->
                        Expect.all
                            [ \_ -> Expect.equal "ep1" g.ep
                            , \_ -> Expect.equal 3 g.seq
                            , \_ -> Expect.equal (Just baseSnap) g.snap
                            , \_ -> Expect.equal 90 g.displayTl
                            ]
                            ()

                    other ->
                        Expect.fail ("expected Accepted, got " ++ Debug.toString other)
        , test "same e and s <= seq is Ignored" <|
            \_ ->
                case Guest.applySt baseSnap Guest.init of
                    Guest.Accepted g0 ->
                        let
                            older =
                                { baseSnap | s = 2 }

                            same =
                                { baseSnap | s = 3 }
                        in
                        Expect.all
                            [ \_ -> Expect.equal Guest.Ignored (Guest.applySt older g0)
                            , \_ -> Expect.equal Guest.Ignored (Guest.applySt same g0)
                            ]
                            ()

                    _ ->
                        Expect.fail "setup Accepted failed"
        , test "same e and higher s is Accepted" <|
            \_ ->
                case Guest.applySt baseSnap Guest.init of
                    Guest.Accepted g0 ->
                        let
                            next =
                                { baseSnap | s = 4, tl = 80, lg = [ "mosso" ] }
                        in
                        case Guest.applySt next g0 of
                            Guest.Accepted g1 ->
                                Expect.all
                                    [ \_ -> Expect.equal 4 g1.seq
                                    , \_ -> Expect.equal 80 g1.displayTl
                                    , \_ -> Expect.equal [ "mosso" ] (Maybe.map .lg g1.snap |> Maybe.withDefault [])
                                    ]
                                    ()

                            other ->
                                Expect.fail ("expected Accepted, got " ++ Debug.toString other)

                    _ ->
                        Expect.fail "setup Accepted failed"
        , test "new episode resets seq gate even if s is lower" <|
            \_ ->
                case Guest.applySt baseSnap Guest.init of
                    Guest.Accepted g0 ->
                        let
                            rematch =
                                { baseSnap | e = "ep2", s = 1, tl = 120 }
                        in
                        case Guest.applySt rematch g0 of
                            Guest.Accepted g1 ->
                                Expect.all
                                    [ \_ -> Expect.equal "ep2" g1.ep
                                    , \_ -> Expect.equal 1 g1.seq
                                    , \_ -> Expect.equal 120 g1.displayTl
                                    ]
                                    ()

                            other ->
                                Expect.fail ("expected Accepted rematch, got " ++ Debug.toString other)

                    _ ->
                        Expect.fail "setup Accepted failed"
        , test "closed Snapshot yields Closed" <|
            \_ ->
                Expect.equal Guest.Closed (Guest.applySt { baseSnap | closed = True } Guest.init)
        , test "invalid pl (empty or >10) yields Invalid" <|
            \_ ->
                Expect.all
                    [ \_ -> Expect.equal Guest.Invalid (Guest.applySt { baseSnap | pl = [] } Guest.init)
                    , \_ ->
                        Expect.equal Guest.Invalid
                            (Guest.applySt
                                { baseSnap
                                    | pl =
                                        List.repeat 11
                                            { n = "X", c = 1, cpu = True, pe = Nothing, au = False }
                                }
                                Guest.init
                            )
                    ]
                    ()
        , test "decodeStMsg reads peer + Snapshot data" <|
            \_ ->
                let
                    raw =
                        Encode.object
                            [ ( "t", Encode.string "st" )
                            , ( "peer", Encode.string "host-peer" )
                            , ( "data", Protocol.encodeSnapshot baseSnap )
                            ]
                in
                case Decode.decodeValue Guest.decodeStMsg raw of
                    Ok msg ->
                        Expect.all
                            [ \_ -> Expect.equal "host-peer" msg.peer
                            , \_ -> Expect.equal False msg.snap.closed
                            , \_ -> Expect.equal "ep1" msg.snap.e
                            , \_ -> Expect.equal 3 msg.snap.s
                            ]
                            ()

                    Err err ->
                        Expect.fail (Decode.errorToString err)
        ]


mineTests : Test
mineTests =
    describe "mine / mySeat"
        [ test "mine is true only for matching pe and non-cpu" <|
            \_ ->
                Expect.all
                    [ \_ -> Expect.equal False (Guest.mine "guest-peer" 0 baseSnap)
                    , \_ -> Expect.equal True (Guest.mine "guest-peer" 1 baseSnap)
                    , \_ -> Expect.equal False (Guest.mine "other" 1 baseSnap)
                    , \_ ->
                        Expect.equal False
                            (Guest.mine "guest-peer"
                                1
                                { baseSnap
                                    | pl =
                                        [ { n = "Host", c = 10, cpu = False, pe = Just "host-peer", au = False }
                                        , { n = "Ospite", c = 9, cpu = True, pe = Just "guest-peer", au = False }
                                        ]
                                }
                            )
                    ]
                    ()
        , test "mySeat finds pe index" <|
            \_ ->
                Expect.equal (Just 1) (Guest.mySeat "guest-peer" baseSnap)
        ]


displayTlTests : Test
displayTlTests =
    describe "tickDisplayTl (cosmetic only)"
        [ test "ticks down when playable; never authors Match" <|
            \_ ->
                case Guest.applySt baseSnap Guest.init of
                    Guest.Accepted g0 ->
                        let
                            g1 =
                                Guest.tickDisplayTl 1.5 g0
                        in
                        Expect.within (Expect.Absolute 0.001) 88.5 g1.displayTl

                    _ ->
                        Expect.fail "setup failed"
        , test "does not tick while paused / over / modal / timer phase" <|
            \_ ->
                case Guest.applySt { baseSnap | pa = True, tl = 50 } Guest.init of
                    Guest.Accepted g0 ->
                        Expect.equal 50 (Guest.tickDisplayTl 2 g0).displayTl

                    _ ->
                        Expect.fail "setup failed"
        ]


encodeActTests : Test
encodeActTests =
    describe "encodeEmitAct"
        [ test "wraps act topic for peerCmd emit" <|
            \_ ->
                let
                    v =
                        Guest.encodeEmitAct (Tap 7)
                in
                Expect.all
                    [ \_ ->
                        Expect.equal (Ok "emit")
                            (Decode.decodeValue (Decode.field "op" Decode.string) v)
                    , \_ ->
                        Expect.equal (Ok "act")
                            (Decode.decodeValue (Decode.field "topic" Decode.string) v)
                    , \_ ->
                        Expect.equal (Ok (Tap 7))
                            (Decode.decodeValue (Decode.field "data" Protocol.decodeAction) v)
                    ]
                    ()
        ]
