module PageSetup exposing (tests)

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
        , test "SetMode Online flips mode and settings.mode without intent" <|
            \_ ->
                let
                    ( after, intent ) =
                        Setup.update (SetMode Setup.Online) Setup.init
                in
                Expect.all
                    [ \_ -> Expect.equal NoIntent intent
                    , \_ -> Expect.equal Setup.Online after.mode
                    , \_ -> Expect.equal "online" after.settings.mode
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
                    , \_ -> Expect.equal Setup.init.onlineCode after.onlineCode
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
        , test "CreateTable returns RequestCreateTable" <|
            \_ ->
                Expect.equal RequestCreateTable
                    (Setup.update CreateTable Setup.init |> Tuple.second)
        , test "JoinTable returns RequestJoinTable" <|
            \_ ->
                Expect.equal RequestJoinTable
                    (Setup.update JoinTable Setup.init |> Tuple.second)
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
        , test "OnlineCodeInput lowercases and truncates to 4" <|
            \_ ->
                let
                    ( after, intent ) =
                        Setup.update (OnlineCodeInput "AbCdEf") Setup.init
                in
                Expect.all
                    [ \_ -> Expect.equal NoIntent intent
                    , \_ -> Expect.equal "abcd" after.onlineCode
                    ]
                    ()
        ]
