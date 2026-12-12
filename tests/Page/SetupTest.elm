module Page.SetupTest exposing (tests)

{-| Page.Setup form msgs change Setup.Model only; leave-Setup actions are intents.
-}

import Expect
import Page.Setup as Setup exposing (Intent(..), Msg(..))
import Test exposing (Test, describe, test)


tests : Test
tests =
    describe "Page.Setup update"
        [ test "IncPlayers grows roster in Setup.Model only" <|
            \_ ->
                let
                    before =
                        Setup.init

                    n0 =
                        List.length before.settings.players

                    ( after, intent ) =
                        Setup.update IncPlayers before
                in
                Expect.all
                    [ \_ -> Expect.equal NoIntent intent
                    , \_ -> Expect.equal (n0 + 1) (List.length after.settings.players)
                    , \_ -> Expect.equal before.mode after.mode
                    ]
                    ()
        , test "NameInput updates player name in Setup.Model" <|
            \_ ->
                let
                    ( after, intent ) =
                        Setup.update (NameInput 0 "Giovanni") Setup.init
                in
                Expect.all
                    [ \_ -> Expect.equal NoIntent intent
                    , \_ ->
                        Expect.equal (Just "Giovanni")
                            (after.settings.players |> List.head |> Maybe.map .name)
                    ]
                    ()
        , test "SetMode Online requests enter Lobby without flipping Setup mode" <|
            \_ ->
                let
                    ( after, intent ) =
                        Setup.update (SetMode Setup.Online) Setup.init
                in
                Expect.all
                    [ \_ -> Expect.equal RequestEnterLobby intent
                    , \_ -> Expect.equal Setup.Local after.mode
                    , \_ -> Expect.equal Setup.init after
                    ]
                    ()
        , test "SetSound changes settings.sound only" <|
            \_ ->
                let
                    ( after, intent ) =
                        Setup.update (SetSound False) Setup.init
                in
                Expect.all
                    [ \_ -> Expect.equal NoIntent intent
                    , \_ -> Expect.equal False after.settings.sound
                    ]
                    ()
        , test "StartMatch returns RequestStartLocal without mutating model" <|
            \_ ->
                let
                    before =
                        Setup.init

                    ( after, intent ) =
                        Setup.update StartMatch before
                in
                Expect.all
                    [ \_ -> Expect.equal RequestStartLocal intent
                    , \_ -> Expect.equal before after
                    ]
                    ()
        , test "ToggleCpu flips cpu flag on indexed player" <|
            \_ ->
                let
                    before =
                        Setup.init

                    wasCpu =
                        before.settings.players
                            |> List.drop 1
                            |> List.head
                            |> Maybe.map .cpu
                            |> Maybe.withDefault False

                    ( after, intent ) =
                        Setup.update (ToggleCpu 1) before

                    nowCpu =
                        after.settings.players
                            |> List.drop 1
                            |> List.head
                            |> Maybe.map .cpu
                            |> Maybe.withDefault wasCpu
                in
                Expect.all
                    [ \_ -> Expect.equal NoIntent intent
                    , \_ -> Expect.equal (not wasCpu) nowCpu
                    ]
                    ()
        ]
