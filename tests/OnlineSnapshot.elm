module OnlineSnapshot exposing (tests)

{-| Match→Snapshot projection seam.
-}

import Domain.Match as Match
import Expect
import Local.Session as Session
import Online.Snapshot as Snapshot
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


bindingsTwo : List { peer : Maybe String, away : Bool, auto : Bool }
bindingsTwo =
    [ { peer = Just "host-id", away = False, auto = False }
    , { peer = Just "guest-id", away = False, auto = False }
    ]


tests : Test
tests =
    describe "Online.Snapshot"
        [ test "makeSnapshot bumps seq and embeds peer pe from bindings" <|
            \_ ->
                let
                    ( snap, seq1 ) =
                        Snapshot.makeSnapshot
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
        ]
