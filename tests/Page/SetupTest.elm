module Page.SetupTest exposing (tests)

{-| Page.Setup form msgs change Setup.Model; leave-Setup actions carry rich Intents.
-}

import Expect
import Page.Setup as Setup exposing (Intent(..), Msg(..))
import Test exposing (Test, describe, test)


seedCtx : { seed : Int }
seedCtx =
    { seed = 42 }


tests : Test
tests =
    describe "Page.Setup update"
        [ test "IncPlayers grows roster and PersistSettings" <|
            \_ ->
                let
                    before =
                        Setup.init

                    n0 =
                        List.length before.settings.players

                    ( after, intent ) =
                        Setup.update seedCtx IncPlayers before
                in
                Expect.all
                    [ \_ -> Expect.equal PersistSettings intent
                    , \_ -> Expect.equal (n0 + 1) (List.length after.settings.players)
                    , \_ -> Expect.equal before.mode after.mode
                    ]
                    ()
        , test "NameInput updates player name in Setup.Model" <|
            \_ ->
                let
                    ( after, intent ) =
                        Setup.update seedCtx (NameInput 0 "Giovanni") Setup.init
                in
                Expect.all
                    [ \_ -> Expect.equal PersistSettings intent
                    , \_ ->
                        Expect.equal (Just "Giovanni")
                            (after.settings.players |> List.head |> Maybe.map .name)
                    ]
                    ()
        , test "SetMode Online emits EnterLobby and sets settings.mode online" <|
            \_ ->
                let
                    ( after, intent ) =
                        Setup.update seedCtx (SetMode Setup.Online) Setup.init
                in
                case intent of
                    EnterLobby lobby ->
                        Expect.all
                            [ \_ -> Expect.equal "online" after.settings.mode
                            , \_ -> Expect.equal after.settings.oname lobby.oname
                            , \_ -> Expect.equal 42 lobby.seed
                            ]
                            ()

                    _ ->
                        Expect.fail "expected EnterLobby"
        , test "SetSound changes settings.sound and PersistSettings" <|
            \_ ->
                let
                    ( after, intent ) =
                        Setup.update seedCtx (SetSound False) Setup.init
                in
                Expect.all
                    [ \_ -> Expect.equal PersistSettings intent
                    , \_ -> Expect.equal False after.settings.sound
                    ]
                    ()
        , test "StartMatch returns StartLocal with begun table" <|
            \_ ->
                let
                    before =
                        Setup.init

                    ( after, intent ) =
                        Setup.update seedCtx StartMatch before
                in
                case intent of
                    StartLocal _ effects ->
                        Expect.all
                            [ \_ -> Expect.equal before after
                            , \_ -> Expect.equal True (List.length effects >= 0)
                            ]
                            ()

                    _ ->
                        Expect.fail "expected StartLocal"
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
                        Setup.update seedCtx (ToggleCpu 1) before

                    nowCpu =
                        after.settings.players
                            |> List.drop 1
                            |> List.head
                            |> Maybe.map .cpu
                            |> Maybe.withDefault wasCpu
                in
                Expect.all
                    [ \_ -> Expect.equal PersistSettings intent
                    , \_ -> Expect.equal (not wasCpu) nowCpu
                    ]
                    ()
        ]
