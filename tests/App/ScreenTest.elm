module App.ScreenTest exposing (tests)

{-| Screen FSM: Setup ⇄ Lobby → Table → Over → Setup.
Tests the query / step / withTable external seam.
-}

import App.Screen as Screen exposing (Event(..), Query(..), TablePlay(..))
import Domain.Match as Match
import Expect
import Online.Protocol exposing (Snapshot)
import Page.Lobby as Lobby
import Page.Over as Over
import Page.Setup as Setup
import Page.Table.Guest as GuestTable
import Page.Table.Host as HostTable
import Page.Table.Local as LocalTable
import Test exposing (Test, describe, test)


sampleMatch : Match.Match
sampleMatch =
    Match.deal
        { names = [ "A", "B" ]
        , dealer = 0
        , deck = Match.buildDeck
        }


sampleSnap : Snapshot
sampleSnap =
    { closed = False
    , e = "ep1"
    , s = 1
    , tk = "norm"
    , pl =
        [ { n = "Host", c = 10, cpu = False, pe = Just "host-peer", au = False }
        , { n = "Ospite", c = 9, cpu = False, pe = Just "guest-peer", au = False }
        ]
    , top = []
    , cn = 0
    , bu = 0
    , cl = ""
    , hot = False
    , bd = []
    , lg = []
    , tu = 0
    , w = 1
    , ws = ""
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


sampleSetup : Setup.Model
sampleSetup =
    let
        s =
            Setup.init
    in
    { s | mode = Setup.Local }


sampleLobby : Screen.LobbyModel
sampleLobby =
    let
        l =
            Lobby.init { oname = "Host", seed = 1 }
    in
    let
        p =
            l.presence
    in
    { l | presence = { p | onlineCode = "abcd" } }


sampleLocal : LocalTable.Model
sampleLocal =
    LocalTable.withMatch sampleMatch


sampleHost : HostTable.Model
sampleHost =
    HostTable.withMatch sampleMatch


sampleGuest : GuestTable.Model
sampleGuest =
    GuestTable.withSnapshot sampleSnap


tableLocal : Screen.TableModel
tableLocal =
    Local sampleLocal


atSetup : Screen.Screen -> Bool
atSetup screen =
    case Screen.query screen of
        AtSetup _ ->
            True

        _ ->
            False


atTable : Screen.Screen -> Bool
atTable screen =
    case Screen.query screen of
        AtTable _ ->
            True

        _ ->
            False


atOver : Screen.Screen -> Bool
atOver screen =
    case Screen.query screen of
        AtOver _ ->
            True

        _ ->
            False


tests : Test
tests =
    describe "Screen FSM (Setup⇄Lobby→Table→Over→Setup)"
        [ test "boots on Setup with Setup payload and no Match or Snapshot" <|
            \_ ->
                let
                    screen =
                        Screen.setup sampleSetup
                in
                Expect.all
                    [ \_ -> Expect.equal (AtSetup sampleSetup) (Screen.query screen)
                    , \_ -> Expect.equal Nothing (Screen.match screen)
                    , \_ -> Expect.equal Nothing (Screen.snapshot screen)
                    ]
                    ()
        , test "legal Setup → Lobby keeps lobby payload" <|
            \_ ->
                case Screen.step (EnterLobby sampleLobby) (Screen.setup sampleSetup) of
                    Just screen ->
                        Expect.equal (AtLobby sampleLobby) (Screen.query screen)

                    Nothing ->
                        Expect.fail "Setup → Lobby should succeed"
        , test "legal Lobby → Setup restores Setup payload" <|
            \_ ->
                case
                    Screen.setup sampleSetup
                        |> Screen.step (EnterLobby sampleLobby)
                        |> Maybe.andThen (Screen.step (QuitTo sampleSetup))
                of
                    Just screen ->
                        Expect.equal (AtSetup sampleSetup) (Screen.query screen)

                    Nothing ->
                        Expect.fail "Lobby → Setup should succeed"
        , test "legal Setup → Table Local keeps Match present" <|
            \_ ->
                case Screen.step (EnterTable tableLocal) (Screen.setup sampleSetup) of
                    Just screen ->
                        Expect.all
                            [ \_ -> Expect.equal True (atTable screen)
                            , \_ -> Expect.equal (Just sampleMatch) (Screen.match screen)
                            , \_ -> Expect.equal Nothing (Screen.snapshot screen)
                            ]
                            ()

                    Nothing ->
                        Expect.fail "Setup → Table Local should succeed"
        , test "legal Lobby → Table Host keeps Match present" <|
            \_ ->
                case
                    Screen.setup sampleSetup
                        |> Screen.step (EnterLobby sampleLobby)
                        |> Maybe.andThen (Screen.step (EnterTable (Host sampleHost)))
                of
                    Just screen ->
                        Expect.all
                            [ \_ -> Expect.equal True (atTable screen)
                            , \_ -> Expect.equal (Just sampleMatch) (Screen.match screen)
                            ]
                            ()

                    Nothing ->
                        Expect.fail "Lobby → Table Host should succeed"
        , test "legal Table leave → Lobby returns session payload" <|
            \_ ->
                case
                    Screen.setup sampleSetup
                        |> Screen.step (EnterLobby sampleLobby)
                        |> Maybe.andThen (Screen.step (EnterTable (Host sampleHost)))
                        |> Maybe.andThen (Screen.step (EnterLobby sampleLobby))
                of
                    Just screen ->
                        Expect.equal (AtLobby sampleLobby) (Screen.query screen)

                    Nothing ->
                        Expect.fail "Table → Lobby should succeed"
        , test "legal Over host-gone → Lobby returns session payload" <|
            \_ ->
                case
                    Screen.setup sampleSetup
                        |> Screen.step (EnterTable (Guest sampleGuest))
                        |> Maybe.andThen (Screen.step Finish)
                        |> Maybe.andThen (Screen.step (EnterLobby sampleLobby))
                of
                    Just screen ->
                        Expect.equal (AtLobby sampleLobby) (Screen.query screen)

                    Nothing ->
                        Expect.fail "Over → Lobby should succeed"
        , test "legal Setup → Table Guest keeps Snapshot present" <|
            \_ ->
                case Screen.step (EnterTable (Guest sampleGuest)) (Screen.setup sampleSetup) of
                    Just screen ->
                        Expect.all
                            [ \_ -> Expect.equal True (atTable screen)
                            , \_ -> Expect.equal (Just sampleSnap) (Screen.snapshot screen)
                            , \_ -> Expect.equal Nothing (Screen.match screen)
                            ]
                            ()

                    Nothing ->
                        Expect.fail "Setup → Table Guest should succeed"
        , test "legal Table → Over → Quit → Setup clears payload" <|
            \_ ->
                let
                    path =
                        Screen.setup sampleSetup
                            |> Screen.step (EnterTable tableLocal)
                            |> Maybe.andThen (Screen.step Finish)
                            |> Maybe.andThen (Screen.step (QuitTo sampleSetup))
                in
                case path of
                    Just screen ->
                        Expect.all
                            [ \_ -> Expect.equal (AtSetup sampleSetup) (Screen.query screen)
                            , \_ -> Expect.equal Nothing (Screen.match screen)
                            ]
                            ()

                    Nothing ->
                        Expect.fail "Table → Over → Setup should succeed"
        , test "legal Table → Quit → Setup without Over" <|
            \_ ->
                case
                    Screen.setup sampleSetup
                        |> Screen.step (EnterTable (Host sampleHost))
                        |> Maybe.andThen (Screen.step (QuitTo sampleSetup))
                of
                    Just screen ->
                        Expect.equal True (atSetup screen)

                    Nothing ->
                        Expect.fail "quit from Table should succeed"
        , test "legal Over → Rematch → Table with new Match" <|
            \_ ->
                let
                    rematch =
                        Match.deal
                            { names = [ "X", "Y" ]
                            , dealer = 1
                            , deck = Match.buildDeck
                            }

                    path =
                        Screen.setup sampleSetup
                            |> Screen.step (EnterTable (Host sampleHost))
                            |> Maybe.andThen (Screen.step Finish)
                            |> Maybe.andThen (Screen.step (Rematch (Host (HostTable.withMatch rematch))))
                in
                case path of
                    Just screen ->
                        Expect.all
                            [ \_ -> Expect.equal True (atTable screen)
                            , \_ -> Expect.equal (Just rematch) (Screen.match screen)
                            ]
                            ()

                    Nothing ->
                        Expect.fail "Over rematch should succeed"
        , test "FinishWith carries updated Match into Over" <|
            \_ ->
                let
                    ended =
                        { sampleMatch | over = True }

                    endedLocal =
                        LocalTable.withMatch ended
                in
                case
                    Screen.setup sampleSetup
                        |> Screen.step (EnterTable tableLocal)
                        |> Maybe.andThen (Screen.step (FinishWith (Local endedLocal)))
                of
                    Just screen ->
                        Expect.all
                            [ \_ -> Expect.equal True (atOver screen)
                            , \_ -> Expect.equal (Just ended) (Screen.match screen)
                            , \_ ->
                                case Screen.query screen of
                                    AtTable _ ->
                                        Expect.fail "should not stay at Table"

                                    _ ->
                                        Expect.pass
                            ]
                            ()

                    Nothing ->
                        Expect.fail "FinishWith should succeed"
        , test "UpdateTable replaces Match while staying at Table" <|
            \_ ->
                let
                    bumped =
                        { sampleMatch | next = 1 }

                    bumpedLocal =
                        LocalTable.withMatch bumped
                in
                case
                    Screen.setup sampleSetup
                        |> Screen.step (EnterTable tableLocal)
                        |> Maybe.andThen (Screen.step (UpdateTable (Local bumpedLocal)))
                of
                    Just screen ->
                        Expect.all
                            [ \_ -> Expect.equal (AtTable (Local bumpedLocal)) (Screen.query screen)
                            , \_ -> Expect.equal (Just bumped) (Screen.match screen)
                            ]
                            ()

                    Nothing ->
                        Expect.fail "Update at Table should succeed"
        , test "UpdateOver replaces Snapshot while staying at Over" <|
            \_ ->
                let
                    overSnap =
                        { sampleSnap | ov = True, s = 9 }
                in
                case
                    Screen.setup sampleSetup
                        |> Screen.step (EnterTable (Guest sampleGuest))
                        |> Maybe.andThen (Screen.step Finish)
                        |> Maybe.andThen (Screen.step (UpdateOver (Over.fromGuest (GuestTable.withSnapshot overSnap))))
                of
                    Just screen ->
                        Expect.all
                            [ \_ -> Expect.equal True (atOver screen)
                            , \_ -> Expect.equal (Just overSnap) (Screen.snapshot screen)
                            ]
                            ()

                    Nothing ->
                        Expect.fail "Update at Over should succeed"
        , test "illegal Setup → Finish is rejected" <|
            \_ ->
                Expect.equal Nothing (Screen.step Finish (Screen.setup sampleSetup))
        , test "illegal Setup → QuitTo is rejected" <|
            \_ ->
                Expect.equal Nothing (Screen.step (QuitTo sampleSetup) (Screen.setup sampleSetup))
        , test "illegal Setup → Rematch is rejected" <|
            \_ ->
                Expect.equal Nothing (Screen.step (Rematch (Local sampleLocal)) (Screen.setup sampleSetup))
        , test "illegal Table → EnterTable is rejected" <|
            \_ ->
                case Screen.step (EnterTable tableLocal) (Screen.setup sampleSetup) of
                    Just table ->
                        Expect.equal Nothing (Screen.step (EnterTable (Host sampleHost)) table)

                    Nothing ->
                        Expect.fail "enter table should work"
        , test "illegal Table → Rematch is rejected" <|
            \_ ->
                case Screen.step (EnterTable tableLocal) (Screen.setup sampleSetup) of
                    Just table ->
                        Expect.equal Nothing (Screen.step (Rematch (Local sampleLocal)) table)

                    Nothing ->
                        Expect.fail "enter table should work"
        , test "illegal Over → Finish is rejected" <|
            \_ ->
                case
                    Screen.setup sampleSetup
                        |> Screen.step (EnterTable tableLocal)
                        |> Maybe.andThen (Screen.step Finish)
                of
                    Just over ->
                        Expect.equal Nothing (Screen.step Finish over)

                    Nothing ->
                        Expect.fail "path to Over should work"
        , test "illegal Lobby → Finish is rejected" <|
            \_ ->
                case Screen.step (EnterLobby sampleLobby) (Screen.setup sampleSetup) of
                    Just lobby ->
                        Expect.equal Nothing (Screen.step Finish lobby)

                    Nothing ->
                        Expect.fail "enter lobby should work"
        , describe "withTable Match sync"
            [ test "updates Match at Table while play continues" <|
                \_ ->
                    let
                        bumped =
                            { sampleMatch | next = 1 }

                        bumpedLocal =
                            LocalTable.withMatch bumped

                        screen =
                            Screen.setup sampleSetup
                                |> Screen.step (EnterTable tableLocal)
                                |> Maybe.map (Screen.withTable (Local bumpedLocal))
                    in
                    case screen of
                        Just s ->
                            Expect.all
                                [ \_ -> Expect.equal True (atTable s)
                                , \_ -> Expect.equal (Just bumped) (Screen.match s)
                                ]
                                ()

                        Nothing ->
                            Expect.fail "withTable should update in-progress Table"
            , test "moves Host Table to Over when Match ends" <|
                \_ ->
                    let
                        ended =
                            { sampleMatch | over = True }

                        endedHost =
                            HostTable.withMatch ended

                        screen =
                            Screen.setup sampleSetup
                                |> Screen.step (EnterTable (Host sampleHost))
                                |> Maybe.map (Screen.withTable (Host endedHost))
                    in
                    case screen of
                        Just s ->
                            Expect.all
                                [ \_ -> Expect.equal True (atOver s)
                                , \_ -> Expect.equal (Just ended) (Screen.match s)
                                ]
                                ()

                        Nothing ->
                            Expect.fail "withTable should move Host Table to Over"
            ]
        , describe "withTable Guest"
            [ test "enters Table from Setup when snapshot is in play" <|
                \_ ->
                    let
                        screen =
                            Screen.withTable (Guest sampleGuest) (Screen.setup sampleSetup)
                    in
                    Expect.all
                        [ \_ -> Expect.equal True (atTable screen)
                        , \_ -> Expect.equal (Just sampleSnap) (Screen.snapshot screen)
                        ]
                        ()
            , test "enters Over from Setup when snapshot is already finished" <|
                \_ ->
                    let
                        overSnap =
                            { sampleSnap | ov = True }

                        screen =
                            Screen.withTable (Guest (GuestTable.withSnapshot overSnap)) (Screen.setup sampleSetup)
                    in
                    Expect.all
                        [ \_ -> Expect.equal True (atOver screen)
                        , \_ -> Expect.equal (Just overSnap) (Screen.snapshot screen)
                        ]
                        ()
            , test "rematches Over to Table when snapshot clears game-over" <|
                \_ ->
                    let
                        overSnap =
                            { sampleSnap | ov = True }

                        inPlay =
                            { sampleSnap | ov = False, s = 2 }

                        over =
                            Screen.setup sampleSetup
                                |> Screen.step (EnterTable (Guest (GuestTable.withSnapshot overSnap)))
                                |> Maybe.andThen (Screen.step Finish)
                    in
                    case Maybe.map (Screen.withTable (Guest (GuestTable.withSnapshot inPlay))) over of
                        Just screen ->
                            Expect.all
                                [ \_ -> Expect.equal True (atTable screen)
                                , \_ -> Expect.equal (Just inPlay) (Screen.snapshot screen)
                                ]
                                ()

                        Nothing ->
                            Expect.fail "withTable should rematch Guest Over to Table"
            , test "updates Snapshot at Over while game-over persists" <|
                \_ ->
                    let
                        overSnap =
                            { sampleSnap | ov = True, go = Just { w = "Host", rank = [ "Host" ], st = "ok" } }

                        newer =
                            { overSnap | s = 42 }

                        over =
                            Screen.setup sampleSetup
                                |> Screen.step (EnterTable (Guest (GuestTable.withSnapshot overSnap)))
                                |> Maybe.andThen (Screen.step Finish)
                    in
                    case Maybe.map (Screen.withTable (Guest (GuestTable.withSnapshot newer))) over of
                        Just screen ->
                            Expect.all
                                [ \_ -> Expect.equal True (atOver screen)
                                , \_ -> Expect.equal (Just newer) (Screen.snapshot screen)
                                ]
                                ()

                        Nothing ->
                            Expect.fail "withTable should refresh Guest Over snapshot"
            ]
        ]
