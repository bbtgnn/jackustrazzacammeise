module OnlineHost exposing (tests)

{-| Seam 3: seat binding / leave-rejoin + Host act mapping + lobby/rematch plans.
-}

import Domain.Match as Match
import Expect
import Json.Decode as Decode
import Json.Encode as Encode
import Local.Session as Session
import Online.Host as Host
import Online.Protocol as Protocol exposing (Action(..))
import Test exposing (Test, describe, test)


twoHumanMatch : Match.Match
twoHumanMatch =
    Session.startMatch
        { names = [ "Banco", "Ospite" ]
        , cpus = [ False, False ]
        , dealer = 0
        , deck = Match.buildDeck
        , minSeconds = Nothing
        }


bindingsTwo : List Host.Binding
bindingsTwo =
    [ { peer = Just "host-id", away = False, auto = False }
    , { peer = Just "guest-id", away = False, auto = False }
    ]


tests : Test
tests =
    describe "Online.Host (seam 3 + act / lobby)"
        [ leaveRejoinTests
        , actMappingTests
        , lobbyRematchTests
        , snapshotWireTests
        ]


leaveRejoinTests : Test
leaveRejoinTests =
    describe "seatLeft / seatBack"
        [ test "seatLeft flips Match cpu and marks away outside Seat" <|
            \_ ->
                case Host.seatLeft "guest-id" bindingsTwo twoHumanMatch of
                    Nothing ->
                        Expect.fail "expected leave to bind"

                    Just out ->
                        Expect.all
                            [ \_ -> Expect.equal 1 out.seat
                            , \_ ->
                                Expect.equal True
                                    (Match.seats out.match
                                        |> List.drop 1
                                        |> List.head
                                        |> Maybe.map .cpu
                                        |> Maybe.withDefault False
                                    )
                            , \_ ->
                                Expect.equal
                                    (Just { peer = Just "guest-id", away = True, auto = False })
                                    (List.drop 1 out.bindings |> List.head)
                            , \_ -> Expect.equal False out.resolvePrompt
                            , \_ -> Expect.equal False out.clearWait
                            ]
                            ()
        , test "seatLeft while waiting on that seat asks clearWait" <|
            \_ ->
                let
                    m =
                        Match.beginWait twoHumanMatch

                    next =
                        Match.nextSeat m

                    peer =
                        List.drop next bindingsTwo
                            |> List.head
                            |> Maybe.andThen .peer
                            |> Maybe.withDefault ""
                in
                case Host.seatLeft peer bindingsTwo m of
                    Nothing ->
                        Expect.fail ("leave peer=" ++ peer)

                    Just out ->
                        Expect.equal True out.clearWait
        , test "seatBack restores peer by name.startsWith and clears cpu" <|
            \_ ->
                case Host.seatLeft "guest-id" bindingsTwo twoHumanMatch of
                    Nothing ->
                        Expect.fail "leave first"

                    Just left ->
                        case
                            Host.seatBack
                                { peer = "guest-id-2", name = "Ospite", sameTab = False }
                                left.bindings
                                left.match
                        of
                            Nothing ->
                                Expect.fail "rejoin should restore"

                            Just back ->
                                Expect.all
                                    [ \_ -> Expect.equal 1 back.seat
                                    , \_ ->
                                        Expect.equal False
                                            (Match.seats back.match
                                                |> List.drop 1
                                                |> List.head
                                                |> Maybe.map .cpu
                                                |> Maybe.withDefault True
                                            )
                                    , \_ ->
                                        Expect.equal
                                            (Just { peer = Just "guest-id-2", away = False, auto = False })
                                            (List.drop 1 back.bindings |> List.head)
                                    ]
                                    ()
        , test "seatBack ignores sameTab and empty name" <|
            \_ ->
                case Host.seatLeft "guest-id" bindingsTwo twoHumanMatch of
                    Nothing ->
                        Expect.fail "leave"

                    Just left ->
                        Expect.all
                            [ \_ ->
                                Expect.equal Nothing
                                    (Host.seatBack
                                        { peer = "x", name = "Ospite", sameTab = True }
                                        left.bindings
                                        left.match
                                    )
                            , \_ ->
                                Expect.equal Nothing
                                    (Host.seatBack
                                        { peer = "x", name = "", sameTab = False }
                                        left.bindings
                                        left.match
                                    )
                            ]
                            ()
        , test "seatForPeer skips cpu seats" <|
            \_ ->
                case Host.seatLeft "guest-id" bindingsTwo twoHumanMatch of
                    Nothing ->
                        Expect.fail "leave"

                    Just left ->
                        Expect.all
                            [ \_ -> Expect.equal (Just 0) (Host.seatForPeer "host-id" left.bindings left.match)
                            , \_ -> Expect.equal Nothing (Host.seatForPeer "guest-id" left.bindings left.match)
                            ]
                            ()
        ]


actMappingTests : Test
actMappingTests =
    describe "interpretAct"
        [ test "tap maps when waiting on peer seat and seq ok" <|
            \_ ->
                Expect.equal Host.DoTap
                    (Host.interpretAct (Tap 5)
                        { seat = 0
                        , waiting = True
                        , next = 0
                        , waitSeq = 4
                        , promptSeat = Nothing
                        }
                    )
        , test "tap ignored when seq too old or wrong seat" <|
            \_ ->
                Expect.all
                    [ \_ ->
                        Expect.equal Host.Ignore
                            (Host.interpretAct (Tap 2)
                                { seat = 0
                                , waiting = True
                                , next = 0
                                , waitSeq = 4
                                , promptSeat = Nothing
                                }
                            )
                    , \_ ->
                        Expect.equal Host.Ignore
                            (Host.interpretAct (Tap 9)
                                { seat = 1
                                , waiting = True
                                , next = 0
                                , waitSeq = 1
                                , promptSeat = Nothing
                                }
                            )
                    ]
                    ()
        , test "pick/reg/swap/done map to Answers for prompt seat" <|
            \_ ->
                Expect.all
                    [ \_ ->
                        Expect.equal (Host.DoAnswer (Match.PickFromTarget 2))
                            (Host.interpretAct (Pick 2)
                                { seat = 1
                                , waiting = False
                                , next = 0
                                , waitSeq = 0
                                , promptSeat = Just 1
                                }
                            )
                    , \_ ->
                        Expect.equal (Host.DoAnswer (Match.PlayDrawn 0))
                            (Host.interpretAct (Reg 0)
                                { seat = 1
                                , waiting = False
                                , next = 0
                                , waitSeq = 0
                                , promptSeat = Just 1
                                }
                            )
                    , \_ ->
                        Expect.equal (Host.DoAnswer (Match.SwapSeats 0 2))
                            (Host.interpretAct (Swap 0 2)
                                { seat = 1
                                , waiting = False
                                , next = 0
                                , waitSeq = 0
                                , promptSeat = Just 1
                                }
                            )
                    , \_ ->
                        Expect.equal (Host.DoAnswer Match.Done)
                            (Host.interpretAct Done
                                { seat = 1
                                , waiting = False
                                , next = 0
                                , waitSeq = 0
                                , promptSeat = Just 1
                                }
                            )
                    , \_ ->
                        Expect.equal Host.Ignore
                            (Host.interpretAct Done
                                { seat = 0
                                , waiting = False
                                , next = 0
                                , waitSeq = 0
                                , promptSeat = Just 1
                                }
                            )
                    ]
                    ()
        , test "pause resume auto and hi" <|
            \_ ->
                let
                    ctx =
                        { seat = 0
                        , waiting = False
                        , next = 0
                        , waitSeq = 0
                        , promptSeat = Nothing
                        }
                in
                Expect.all
                    [ \_ -> Expect.equal Host.DoPause (Host.interpretAct Pause ctx)
                    , \_ -> Expect.equal Host.DoResume (Host.interpretAct Resume ctx)
                    , \_ -> Expect.equal (Host.DoAuto True) (Host.interpretAct (Auto True) ctx)
                    , \_ -> Expect.equal Host.Ignore (Host.interpretAct Hi ctx)
                    ]
                    ()
        , test "decodeActMsg reads peer + data" <|
            \_ ->
                let
                    raw =
                        Encode.object
                            [ ( "t", Encode.string "act" )
                            , ( "peer", Encode.string "guest-id" )
                            , ( "data", Protocol.encodeAction (Tap 3) )
                            ]
                in
                case Decode.decodeValue Host.decodeActMsg raw of
                    Ok msg ->
                        Expect.all
                            [ \_ -> Expect.equal "guest-id" msg.peer
                            , \_ -> Expect.equal (Tap 3) msg.action
                            ]
                            ()

                    Err e ->
                        Expect.fail (Decode.errorToString e)
        ]


lobbyRematchTests : Test
lobbyRematchTests =
    describe "lobby seats / rematch"
        [ test "lobbySeatPlans adds host if missing and fills CPU" <|
            \_ ->
                let
                    plans =
                        Host.lobbySeatPlans
                            { me = Just "host-id"
                            , myName = "Banco"
                            , peers =
                                [ { peer = "guest-id", name = "Anna", role = Just "guest", sameTab = False, t = 2 }
                                ]
                            , cpuCount = 2
                            , cpuNames = [ "Nico", "Mimmo", "Tonia" ]
                            }
                in
                Expect.all
                    [ \_ -> Expect.equal 4 (List.length plans)
                    , \_ ->
                        Expect.equal
                            [ { name = "Banco", cpu = False, peer = Just "host-id" }
                            , { name = "Anna", cpu = False, peer = Just "guest-id" }
                            , { name = "Nico", cpu = True, peer = Nothing }
                            , { name = "Mimmo", cpu = True, peer = Nothing }
                            ]
                            plans
                    ]
                    ()
        , test "uniqNames suffixes collisions" <|
            \_ ->
                Expect.equal
                    [ { name = "Jo", cpu = False, peer = Just "a" }
                    , { name = "Jo 2", cpu = False, peer = Just "b" }
                    ]
                    (Host.uniqNames
                        [ { name = "Jo", cpu = False, peer = Just "a" }
                        , { name = "Jo", cpu = False, peer = Just "b" }
                        ]
                    )
        , test "rematchPlans keeps present peers, CPU for missing" <|
            \_ ->
                case Host.seatLeft "guest-id" bindingsTwo twoHumanMatch of
                    Nothing ->
                        Expect.fail "leave"

                    Just left ->
                        let
                            plans =
                                Host.rematchPlans
                                    (List.map .name (Match.seats left.match))
                                    left.bindings
                                    (Match.seats left.match)
                                    [ "host-id" ]
                        in
                        Expect.equal
                            [ { name = "Banco", cpu = False, peer = Just "host-id" }
                            , { name = "Ospite", cpu = True, peer = Nothing }
                            ]
                            plans
        ]


snapshotWireTests : Test
snapshotWireTests =
    describe "makeSnapshot / encodeEmitSt"
        [ test "makeSnapshot bumps seq and embeds peer pe from bindings" <|
            \_ ->
                let
                    ( snap, seq1 ) =
                        Host.makeSnapshot
                            { match = twoHumanMatch
                            , bindings = bindingsTwo
                            , episode = "ep1"
                            , seq = 0
                            , tk = "norm"
                            , tLeft = 90
                            , paused = False
                            , pauseSeat = -1
                            , modal = False
                            , log = [ "inizio" ]
                            , afkLeft = Nothing
                            , waitSeq = 0
                            , fx = []
                            , go = Nothing
                            }
                in
                Expect.all
                    [ \_ -> Expect.equal 1 seq1
                    , \_ -> Expect.equal 1 snap.s
                    , \_ -> Expect.equal "ep1" snap.e
                    , \_ ->
                        Expect.equal
                            [ Just "host-id", Just "guest-id" ]
                            (List.map .pe snap.pl)
                    , \_ -> Expect.equal False (List.head snap.pl |> Maybe.map .cpu |> Maybe.withDefault True)
                    ]
                    ()
        , test "encodeEmitSt wraps trimmed st for peerCmd" <|
            \_ ->
                let
                    ( snap, _ ) =
                        Host.makeSnapshot
                            { match = twoHumanMatch
                            , bindings = bindingsTwo
                            , episode = "e"
                            , seq = 2
                            , tk = "fast"
                            , tLeft = 1
                            , paused = False
                            , pauseSeat = -1
                            , modal = False
                            , log = []
                            , afkLeft = Nothing
                            , waitSeq = 0
                            , fx = []
                            , go = Nothing
                            }

                    longLine =
                        "questa riga di log è volutamente lunga per spingere il payload oltre la soglia di trim del wire oracle"

                    fat =
                        { snap
                            | lg = List.repeat 40 longLine
                            , fx =
                                List.repeat 80
                                    (Protocol.Toast "Titolo molto lungo per far crescere il JSON"
                                        "Sottotitolo anch'esso lungo abbastanza da superare la soglia"
                                    )
                        }

                    cmd =
                        Host.encodeEmitSt fat
                in
                case Decode.decodeValue (Decode.field "op" Decode.string) cmd of
                    Ok "emit" ->
                        case Decode.decodeValue (Decode.field "topic" Decode.string) cmd of
                            Ok "st" ->
                                case Decode.decodeValue (Decode.field "data" Protocol.decodeSnapshot) cmd of
                                    Ok decoded ->
                                        Expect.all
                                            [ \_ -> Expect.atMost 1 (List.length decoded.lg)
                                            , \_ ->
                                                Expect.equal True
                                                    (String.length (Encode.encode 0 (Protocol.encodeSnapshot fat))
                                                        > Protocol.maxWireBytes
                                                    )
                                            ]
                                            ()

                                    Err e ->
                                        Expect.fail (Decode.errorToString e)

                            Ok other ->
                                Expect.fail ("topic=" ++ other)

                            Err e ->
                                Expect.fail (Decode.errorToString e)

                    Ok other ->
                        Expect.fail ("op=" ++ other)

                    Err e ->
                        Expect.fail (Decode.errorToString e)
        ]
