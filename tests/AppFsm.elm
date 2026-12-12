module AppFsm exposing (tests)

{-| Screen FSM: Setup ⇄ Lobby → Table → Over → Setup.
Extends former App FSM tests with Lobby + Setup payload.
-}

import Domain.Match as Match
import Expect
import Online.Protocol as Protocol exposing (Snapshot)
import Page.Lobby as Lobby
import Page.Setup as Setup
import Page.Table.Guest as GuestTable
import Page.Table.Host as HostTable
import Page.Table.Local as LocalTable
import Screen exposing (Event(..), TablePlay(..))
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


sampleBag : Screen.PlayBag
sampleBag =
    Screen.emptyPlayBag


sampleLobby : Screen.LobbyModel
sampleLobby =
    let
        l =
            Lobby.init { oname = "Host", seed = 1 }
    in
    { l | onlineCode = "abcd" }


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
    { play = Local sampleLocal, bag = sampleBag }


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
                    [ \_ -> Expect.equal True (Screen.isSetup screen)
                    , \_ -> Expect.equal (Just sampleSetup) (Screen.setupModel screen)
                    , \_ -> Expect.equal Nothing (Screen.match screen)
                    , \_ -> Expect.equal Nothing (Screen.snapshot screen)
                    ]
                    ()
        , test "legal Setup → Lobby keeps lobby payload" <|
            \_ ->
                case Screen.step (EnterLobby sampleLobby) (Screen.setup sampleSetup) of
                    Just screen ->
                        Expect.all
                            [ \_ -> Expect.equal True (Screen.isLobby screen)
                            , \_ -> Expect.equal (Just sampleLobby) (Screen.lobby screen)
                            , \_ -> Expect.equal Nothing (Screen.setupModel screen)
                            ]
                            ()

                    Nothing ->
                        Expect.fail "Setup → Lobby should succeed"
        , test "legal Lobby → Setup restores Setup payload" <|
            \_ ->
                case
                    Screen.setup sampleSetup
                        |> Screen.step (EnterLobby sampleLobby)
                        |> Maybe.andThen (Screen.quit sampleSetup)
                of
                    Just screen ->
                        Expect.all
                            [ \_ -> Expect.equal True (Screen.isSetup screen)
                            , \_ -> Expect.equal (Just sampleSetup) (Screen.setupModel screen)
                            ]
                            ()

                    Nothing ->
                        Expect.fail "Lobby → Setup should succeed"
        , test "legal Setup → Table Local keeps Match present" <|
            \_ ->
                case Screen.step (EnterTable tableLocal) (Screen.setup sampleSetup) of
                    Just screen ->
                        Expect.all
                            [ \_ -> Expect.equal True (Screen.isTable screen)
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
                        |> Maybe.andThen (Screen.enterHost sampleHost sampleBag)
                of
                    Just screen ->
                        Expect.all
                            [ \_ -> Expect.equal True (Screen.isTable screen)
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
                        |> Maybe.andThen (Screen.enterHost sampleHost sampleBag)
                        |> Maybe.andThen (Screen.enterLobby sampleLobby)
                of
                    Just screen ->
                        Expect.all
                            [ \_ -> Expect.equal True (Screen.isLobby screen)
                            , \_ -> Expect.equal (Just sampleLobby) (Screen.lobby screen)
                            ]
                            ()

                    Nothing ->
                        Expect.fail "Table → Lobby should succeed"
        , test "legal Over host-gone → Lobby returns session payload" <|
            \_ ->
                case
                    Screen.setup sampleSetup
                        |> Screen.enterGuest sampleGuest sampleBag
                        |> Maybe.andThen (Screen.step Finish)
                        |> Maybe.andThen (Screen.enterLobby sampleLobby)
                of
                    Just screen ->
                        Expect.all
                            [ \_ -> Expect.equal True (Screen.isLobby screen)
                            , \_ -> Expect.equal (Just sampleLobby) (Screen.lobby screen)
                            ]
                            ()

                    Nothing ->
                        Expect.fail "Over → Lobby should succeed"
        , test "legal Setup → Table Guest keeps Snapshot present" <|
            \_ ->
                case Screen.enterGuest sampleGuest sampleBag (Screen.setup sampleSetup) of
                    Just screen ->
                        Expect.all
                            [ \_ -> Expect.equal True (Screen.isTable screen)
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
                            |> Maybe.andThen (Screen.quit sampleSetup)
                in
                case path of
                    Just screen ->
                        Expect.all
                            [ \_ -> Expect.equal True (Screen.isSetup screen)
                            , \_ -> Expect.equal Nothing (Screen.match screen)
                            , \_ -> Expect.equal (Just sampleSetup) (Screen.setupModel screen)
                            ]
                            ()

                    Nothing ->
                        Expect.fail "Table → Over → Setup should succeed"
        , test "legal Table → Quit → Setup without Over" <|
            \_ ->
                case
                    Screen.setup sampleSetup
                        |> Screen.enterHost sampleHost sampleBag
                        |> Maybe.andThen (Screen.quit sampleSetup)
                of
                    Just screen ->
                        Expect.equal True (Screen.isSetup screen)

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
                            |> Screen.enterHost sampleHost sampleBag
                            |> Maybe.andThen (Screen.step Finish)
                            |> Maybe.andThen (Screen.rematchHost (HostTable.withMatch rematch) sampleBag)
                in
                case path of
                    Just screen ->
                        Expect.all
                            [ \_ -> Expect.equal True (Screen.isTable screen)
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
                        |> Maybe.andThen (Screen.step (FinishWith { play = Local endedLocal, bag = sampleBag }))
                of
                    Just screen ->
                        Expect.all
                            [ \_ -> Expect.equal True (Screen.isOver screen)
                            , \_ -> Expect.equal (Just ended) (Screen.match screen)
                            , \_ -> Expect.equal (Just endedLocal) (Screen.local screen)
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
                        |> Maybe.andThen (Screen.step (UpdateTable { play = Local bumpedLocal, bag = sampleBag }))
                of
                    Just screen ->
                        Expect.all
                            [ \_ -> Expect.equal True (Screen.isTable screen)
                            , \_ -> Expect.equal (Just bumped) (Screen.match screen)
                            , \_ -> Expect.equal (Just bumpedLocal) (Screen.local screen)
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
                        |> Screen.enterGuest sampleGuest sampleBag
                        |> Maybe.andThen (Screen.step Finish)
                        |> Maybe.andThen (Screen.step (UpdateOver { play = Guest (GuestTable.withSnapshot overSnap), bag = sampleBag }))
                of
                    Just screen ->
                        Expect.all
                            [ \_ -> Expect.equal True (Screen.isOver screen)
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
                Expect.equal Nothing (Screen.quit sampleSetup (Screen.setup sampleSetup))
        , test "illegal Setup → Rematch is rejected" <|
            \_ ->
                Expect.equal Nothing (Screen.rematchLocal sampleLocal sampleBag (Screen.setup sampleSetup))
        , test "illegal Table → EnterTable is rejected" <|
            \_ ->
                case Screen.step (EnterTable tableLocal) (Screen.setup sampleSetup) of
                    Just table ->
                        Expect.equal Nothing (Screen.step (EnterTable { play = Host sampleHost, bag = sampleBag }) table)

                    Nothing ->
                        Expect.fail "enter table should work"
        , test "illegal Table → Rematch is rejected" <|
            \_ ->
                case Screen.step (EnterTable tableLocal) (Screen.setup sampleSetup) of
                    Just table ->
                        Expect.equal Nothing (Screen.rematchLocal sampleLocal sampleBag table)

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
        , describe "syncMatch"
            [ test "updates Match at Table while play continues" <|
                \_ ->
                    let
                        bumped =
                            { sampleMatch | next = 1 }

                        table =
                            Screen.setup sampleSetup
                                |> Screen.step (EnterTable tableLocal)
                    in
                    case Maybe.andThen (Screen.syncMatch bumped) table of
                        Just screen ->
                            Expect.all
                                [ \_ -> Expect.equal True (Screen.isTable screen)
                                , \_ -> Expect.equal (Just bumped) (Screen.match screen)
                                ]
                                ()

                        Nothing ->
                            Expect.fail "syncMatch should update in-progress Table"
            , test "FinishWith when Match ends at Table" <|
                \_ ->
                    let
                        ended =
                            { sampleMatch | over = True }

                        table =
                            Screen.setup sampleSetup
                                |> Screen.enterHost sampleHost sampleBag
                    in
                    case Maybe.andThen (Screen.syncMatch ended) table of
                        Just screen ->
                            Expect.all
                                [ \_ -> Expect.equal True (Screen.isOver screen)
                                , \_ -> Expect.equal (Just ended) (Screen.match screen)
                                ]
                                ()

                        Nothing ->
                            Expect.fail "syncMatch should move Host Table to Over"
            , test "ignores Guest Table" <|
                \_ ->
                    let
                        table =
                            Screen.setup sampleSetup
                                |> Screen.enterGuest sampleGuest sampleBag
                    in
                    Expect.equal Nothing (Maybe.andThen (Screen.syncMatch sampleMatch) table)
            ]
        , describe "syncGuest"
            [ test "enters Table from Setup when snapshot is in play" <|
                \_ ->
                    case Screen.syncGuest sampleGuest sampleBag (Screen.setup sampleSetup) of
                        Just screen ->
                            Expect.all
                                [ \_ -> Expect.equal True (Screen.isTable screen)
                                , \_ -> Expect.equal (Just sampleSnap) (Screen.snapshot screen)
                                ]
                                ()

                        Nothing ->
                            Expect.fail "syncGuest should enter Guest Table from Setup"
            , test "enters Over from Setup when snapshot is already finished" <|
                \_ ->
                    let
                        overSnap =
                            { sampleSnap | ov = True }
                    in
                    case Screen.syncGuest (GuestTable.withSnapshot overSnap) sampleBag (Screen.setup sampleSetup) of
                        Just screen ->
                            Expect.all
                                [ \_ -> Expect.equal True (Screen.isOver screen)
                                , \_ -> Expect.equal (Just overSnap) (Screen.snapshot screen)
                                ]
                                ()

                        Nothing ->
                            Expect.fail "syncGuest should skip to Over for finished snapshot"
            , test "rematches Over to Table when snapshot clears game-over" <|
                \_ ->
                    let
                        overSnap =
                            { sampleSnap | ov = True }

                        inPlay =
                            { sampleSnap | ov = False, s = 2 }

                        over =
                            Screen.setup sampleSetup
                                |> Screen.enterGuest (GuestTable.withSnapshot overSnap) sampleBag
                                |> Maybe.andThen (Screen.step Finish)
                    in
                    case Maybe.andThen (Screen.syncGuest (GuestTable.withSnapshot inPlay) sampleBag) over of
                        Just screen ->
                            Expect.all
                                [ \_ -> Expect.equal True (Screen.isTable screen)
                                , \_ -> Expect.equal (Just inPlay) (Screen.snapshot screen)
                                ]
                                ()

                        Nothing ->
                            Expect.fail "syncGuest should rematch Guest Over to Table"
            , test "updates Snapshot at Over while game-over persists" <|
                \_ ->
                    let
                        overSnap =
                            { sampleSnap | ov = True, go = Just { w = "Host", rank = [ "Host" ], st = "ok" } }

                        newer =
                            { overSnap | s = 42 }

                        over =
                            Screen.setup sampleSetup
                                |> Screen.enterGuest (GuestTable.withSnapshot overSnap) sampleBag
                                |> Maybe.andThen (Screen.step Finish)
                    in
                    case Maybe.andThen (Screen.syncGuest (GuestTable.withSnapshot newer) sampleBag) over of
                        Just screen ->
                            Expect.all
                                [ \_ -> Expect.equal True (Screen.isOver screen)
                                , \_ -> Expect.equal (Just newer) (Screen.snapshot screen)
                                ]
                                ()

                        Nothing ->
                            Expect.fail "syncGuest should refresh Guest Over snapshot"
            ]
        ]
