module AppFsm exposing (tests)

{-| Outer app lifecycle FSM: Setup → Table → Over → Setup.
-}

import App exposing (Event(..), TablePlay(..))
import Domain.Match as Match
import Expect
import Online.Protocol as Protocol exposing (Snapshot)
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


tests : Test
tests =
    describe "App FSM (Setup→Table→Over→Setup)"
        [ test "boots on Setup with no Match or Snapshot" <|
            \_ ->
                Expect.all
                    [ \_ -> Expect.equal True (App.isSetup App.setup)
                    , \_ -> Expect.equal Nothing (App.match App.setup)
                    , \_ -> Expect.equal Nothing (App.snapshot App.setup)
                    ]
                    ()
        , test "legal Setup → Table Local keeps Match present" <|
            \_ ->
                case App.step (EnterTable (Local sampleMatch)) App.setup of
                    Just app ->
                        Expect.all
                            [ \_ -> Expect.equal True (App.isTable app)
                            , \_ -> Expect.equal (Just sampleMatch) (App.match app)
                            , \_ -> Expect.equal Nothing (App.snapshot app)
                            ]
                            ()

                    Nothing ->
                        Expect.fail "Setup → Table Local should succeed"
        , test "legal Setup → Table Host keeps Match present" <|
            \_ ->
                case App.step (EnterTable (Host sampleMatch)) App.setup of
                    Just app ->
                        Expect.all
                            [ \_ -> Expect.equal True (App.isTable app)
                            , \_ -> Expect.equal (Just sampleMatch) (App.match app)
                            ]
                            ()

                    Nothing ->
                        Expect.fail "Setup → Table Host should succeed"
        , test "legal Setup → Table Guest keeps Snapshot present" <|
            \_ ->
                case App.step (EnterTable (Guest sampleSnap)) App.setup of
                    Just app ->
                        Expect.all
                            [ \_ -> Expect.equal True (App.isTable app)
                            , \_ -> Expect.equal (Just sampleSnap) (App.snapshot app)
                            , \_ -> Expect.equal Nothing (App.match app)
                            ]
                            ()

                    Nothing ->
                        Expect.fail "Setup → Table Guest should succeed"
        , test "legal Table → Over → Quit → Setup clears payload" <|
            \_ ->
                let
                    path =
                        App.setup
                            |> App.step (EnterTable (Local sampleMatch))
                            |> Maybe.andThen (App.step Finish)
                            |> Maybe.andThen (App.step Quit)
                in
                case path of
                    Just app ->
                        Expect.all
                            [ \_ -> Expect.equal True (App.isSetup app)
                            , \_ -> Expect.equal Nothing (App.match app)
                            ]
                            ()

                    Nothing ->
                        Expect.fail "Table → Over → Setup should succeed"
        , test "legal Table → Quit → Setup without Over" <|
            \_ ->
                case
                    App.setup
                        |> App.step (EnterTable (Host sampleMatch))
                        |> Maybe.andThen (App.step Quit)
                of
                    Just app ->
                        Expect.equal True (App.isSetup app)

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
                        App.setup
                            |> App.step (EnterTable (Host sampleMatch))
                            |> Maybe.andThen (App.step Finish)
                            |> Maybe.andThen (App.step (Rematch (Host rematch)))
                in
                case path of
                    Just app ->
                        Expect.all
                            [ \_ -> Expect.equal True (App.isTable app)
                            , \_ -> Expect.equal (Just rematch) (App.match app)
                            ]
                            ()

                    Nothing ->
                        Expect.fail "Over rematch should succeed"
        , test "FinishWith carries updated Match into Over" <|
            \_ ->
                let
                    ended =
                        { sampleMatch | over = True }
                in
                case
                    App.setup
                        |> App.step (EnterTable (Local sampleMatch))
                        |> Maybe.andThen (App.step (FinishWith (Local ended)))
                of
                    Just app ->
                        Expect.all
                            [ \_ -> Expect.equal True (App.isOver app)
                            , \_ -> Expect.equal (Just ended) (App.match app)
                            ]
                            ()

                    Nothing ->
                        Expect.fail "FinishWith should succeed"
        , test "Update replaces Match while staying at Table" <|
            \_ ->
                let
                    bumped =
                        { sampleMatch | next = 1 }
                in
                case
                    App.setup
                        |> App.step (EnterTable (Local sampleMatch))
                        |> Maybe.andThen (App.step (Update (Local bumped)))
                of
                    Just app ->
                        Expect.all
                            [ \_ -> Expect.equal True (App.isTable app)
                            , \_ -> Expect.equal (Just bumped) (App.match app)
                            ]
                            ()

                    Nothing ->
                        Expect.fail "Update at Table should succeed"
        , test "Update replaces Snapshot while staying at Over" <|
            \_ ->
                let
                    overSnap =
                        { sampleSnap | ov = True, s = 9 }
                in
                case
                    App.setup
                        |> App.step (EnterTable (Guest sampleSnap))
                        |> Maybe.andThen (App.step Finish)
                        |> Maybe.andThen (App.step (Update (Guest overSnap)))
                of
                    Just app ->
                        Expect.all
                            [ \_ -> Expect.equal True (App.isOver app)
                            , \_ -> Expect.equal (Just overSnap) (App.snapshot app)
                            ]
                            ()

                    Nothing ->
                        Expect.fail "Update at Over should succeed"
        , test "illegal Setup → Finish is rejected" <|
            \_ ->
                Expect.equal Nothing (App.step Finish App.setup)
        , test "illegal Setup → Quit is rejected" <|
            \_ ->
                Expect.equal Nothing (App.step Quit App.setup)
        , test "illegal Setup → Rematch is rejected" <|
            \_ ->
                Expect.equal Nothing (App.step (Rematch (Local sampleMatch)) App.setup)
        , test "illegal Table → EnterTable is rejected" <|
            \_ ->
                case App.step (EnterTable (Local sampleMatch)) App.setup of
                    Just table ->
                        Expect.equal Nothing (App.step (EnterTable (Host sampleMatch)) table)

                    Nothing ->
                        Expect.fail "enter table should work"
        , test "illegal Table → Rematch is rejected" <|
            \_ ->
                case App.step (EnterTable (Local sampleMatch)) App.setup of
                    Just table ->
                        Expect.equal Nothing (App.step (Rematch (Local sampleMatch)) table)

                    Nothing ->
                        Expect.fail "enter table should work"
        , test "illegal Over → Finish is rejected" <|
            \_ ->
                case
                    App.setup
                        |> App.step (EnterTable (Local sampleMatch))
                        |> Maybe.andThen (App.step Finish)
                of
                    Just over ->
                        Expect.equal Nothing (App.step Finish over)

                    Nothing ->
                        Expect.fail "path to Over should work"
        , describe "syncMatch"
            [ test "updates Match at Table while play continues" <|
                \_ ->
                    let
                        bumped =
                            { sampleMatch | next = 1 }

                        table =
                            App.setup
                                |> App.step (EnterTable (Local sampleMatch))
                    in
                    case Maybe.andThen (App.syncMatch bumped) table of
                        Just app ->
                            Expect.all
                                [ \_ -> Expect.equal True (App.isTable app)
                                , \_ -> Expect.equal (Just bumped) (App.match app)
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
                            App.setup
                                |> App.step (EnterTable (Host sampleMatch))
                    in
                    case Maybe.andThen (App.syncMatch ended) table of
                        Just app ->
                            Expect.all
                                [ \_ -> Expect.equal True (App.isOver app)
                                , \_ -> Expect.equal (Just ended) (App.match app)
                                ]
                                ()

                        Nothing ->
                            Expect.fail "syncMatch should move Host Table to Over"
            , test "ignores Guest Table" <|
                \_ ->
                    let
                        table =
                            App.setup
                                |> App.step (EnterTable (Guest sampleSnap))
                    in
                    Expect.equal Nothing (Maybe.andThen (App.syncMatch sampleMatch) table)
            ]
        , describe "syncGuest"
            [ test "enters Table from Setup when snapshot is in play" <|
                \_ ->
                    case App.syncGuest sampleSnap App.setup of
                        Just app ->
                            Expect.all
                                [ \_ -> Expect.equal True (App.isTable app)
                                , \_ -> Expect.equal (Just sampleSnap) (App.snapshot app)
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
                    case App.syncGuest overSnap App.setup of
                        Just app ->
                            Expect.all
                                [ \_ -> Expect.equal True (App.isOver app)
                                , \_ -> Expect.equal (Just overSnap) (App.snapshot app)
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
                            App.setup
                                |> App.step (EnterTable (Guest overSnap))
                                |> Maybe.andThen (App.step Finish)
                    in
                    case Maybe.andThen (App.syncGuest inPlay) over of
                        Just app ->
                            Expect.all
                                [ \_ -> Expect.equal True (App.isTable app)
                                , \_ -> Expect.equal (Just inPlay) (App.snapshot app)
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
                            App.setup
                                |> App.step (EnterTable (Guest overSnap))
                                |> Maybe.andThen (App.step Finish)
                    in
                    case Maybe.andThen (App.syncGuest newer) over of
                        Just app ->
                            Expect.all
                                [ \_ -> Expect.equal True (App.isOver app)
                                , \_ -> Expect.equal (Just newer) (App.snapshot app)
                                ]
                                ()

                        Nothing ->
                            Expect.fail "syncGuest should refresh Guest Over snapshot"
            ]
        ]
