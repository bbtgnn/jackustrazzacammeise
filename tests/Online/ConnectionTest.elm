module Online.ConnectionTest exposing (tests)

import Expect
import Json.Decode as Decode
import Json.Encode as Encode
import Online.Connection as Conn exposing (Event(..), Role(..))
import Test exposing (Test, describe, test)


lobbyPeers : List Conn.PeerInfo
lobbyPeers =
    [ { peer = "host-id", name = "Banco", role = Just "host", sameTab = True, t = 1 }
    , { peer = "guest-id", name = "Ospite", role = Just "guest", sameTab = False, t = 2 }
    ]


tests : Test
tests =
    describe "Online.Connection FSM (Idle→Joining→Lobby→InMatch→Left|HostGone)"
        [ test "legal path Idle → Joining → Lobby keeps code and peers" <|
            \_ ->
                let
                    path =
                        Conn.idle
                            |> Conn.step (StartJoin Host "ab12" "Giò")
                            |> Maybe.andThen (Conn.step (Joined "host-id"))
                            |> Maybe.andThen (Conn.step (PeersChanged lobbyPeers))
                in
                case path of
                    Just conn ->
                        Expect.all
                            [ \_ -> Expect.equal (Just "ab12") (Conn.code conn)
                            , \_ -> Expect.equal (Just Host) (Conn.role conn)
                            , \_ -> Expect.equal True (Conn.isLobby conn)
                            , \_ -> Expect.equal 2 (List.length (Conn.peers conn))
                            ]
                            ()

                    Nothing ->
                        Expect.fail "legal join path should succeed"
        , test "Joining → JoinFailed returns to Idle" <|
            \_ ->
                case
                    Conn.idle
                        |> Conn.step (StartJoin Guest "zzzz" "Anna")
                        |> Maybe.andThen (Conn.step (JoinFailed "nohost"))
                of
                    Just conn ->
                        Expect.equal True (Conn.isIdle conn)

                    Nothing ->
                        Expect.fail "join failure should return Idle"
        , test "Lobby → InMatch → Leave → Left is legal" <|
            \_ ->
                let
                    path =
                        Conn.idle
                            |> Conn.step (StartJoin Host "ab12" "Giò")
                            |> Maybe.andThen (Conn.step (Joined "host-id"))
                            |> Maybe.andThen (Conn.step (PeersChanged lobbyPeers))
                            |> Maybe.andThen (Conn.step MatchStarted)
                            |> Maybe.andThen (Conn.step Leave)
                in
                case path of
                    Just conn ->
                        Expect.equal True (Conn.isLeft conn)

                    Nothing ->
                        Expect.fail "match then leave should succeed"
        , test "Lobby HostGone → HostGone terminal" <|
            \_ ->
                case
                    Conn.idle
                        |> Conn.step (StartJoin Guest "ab12" "Anna")
                        |> Maybe.andThen (Conn.step (Joined "guest-id"))
                        |> Maybe.andThen (Conn.step (PeersChanged lobbyPeers))
                        |> Maybe.andThen (Conn.step HostDeparted)
                of
                    Just conn ->
                        Expect.equal True (Conn.isHostGone conn)

                    Nothing ->
                        Expect.fail "host gone from lobby should succeed"
        , test "illegal Idle → Leave is rejected" <|
            \_ ->
                Expect.equal Nothing (Conn.step Leave Conn.idle)
        , test "illegal Idle → MatchStarted is rejected" <|
            \_ ->
                Expect.equal Nothing (Conn.step MatchStarted Conn.idle)
        , test "illegal Joining → MatchStarted is rejected" <|
            \_ ->
                case Conn.step (StartJoin Host "ab12" "Giò") Conn.idle of
                    Just joining ->
                        Expect.equal Nothing (Conn.step MatchStarted joining)

                    Nothing ->
                        Expect.fail "start join should work"
        , test "peerSub joined/error/peers decode into Connection events" <|
            \_ ->
                let
                    joined =
                        Encode.object
                            [ ( "t", Encode.string "joined" )
                            , ( "peer", Encode.string "p1" )
                            , ( "code", Encode.string "ab12" )
                            , ( "role", Encode.string "host" )
                            ]

                    err =
                        Encode.object
                            [ ( "t", Encode.string "error" )
                            , ( "code", Encode.string "taken" )
                            ]

                    peers =
                        Encode.object
                            [ ( "t", Encode.string "peers" )
                            , ( "peers"
                              , Encode.list identity
                                    [ Encode.object
                                        [ ( "peer", Encode.string "p1" )
                                        , ( "presence"
                                          , Encode.object
                                                [ ( "name", Encode.string "Giò" )
                                                , ( "role", Encode.string "host" )
                                                , ( "t", Encode.int 9 )
                                                ]
                                          )
                                        , ( "sameTab", Encode.bool True )
                                        ]
                                    ]
                              )
                            ]
                in
                Expect.all
                    [ \_ ->
                        case Decode.decodeValue Conn.decodePeerEvent joined of
                            Ok (Joined "p1") ->
                                Expect.pass

                            Ok other ->
                                Expect.fail ("unexpected " ++ Debug.toString other)

                            Err e ->
                                Expect.fail (Decode.errorToString e)
                    , \_ ->
                        case Decode.decodeValue Conn.decodePeerEvent err of
                            Ok (JoinFailed "taken") ->
                                Expect.pass

                            Ok other ->
                                Expect.fail ("unexpected " ++ Debug.toString other)

                            Err e ->
                                Expect.fail (Decode.errorToString e)
                    , \_ ->
                        case Decode.decodeValue Conn.decodePeerEvent peers of
                            Ok (PeersChanged list) ->
                                Expect.equal 1 (List.length list)

                            Ok other ->
                                Expect.fail ("unexpected " ++ Debug.toString other)

                            Err e ->
                                Expect.fail (Decode.errorToString e)
                    ]
                    ()
        , test "encodePresence shape + name trim at encode" <|
            \_ ->
                let
                    value =
                        Conn.encodePresence "  AnnabelleLong  " Conn.Guest 42

                    decoded =
                        Decode.decodeValue
                            (Decode.map3 (\op name role -> ( op, name, role ))
                                (Decode.field "op" Decode.string)
                                (Decode.at [ "presence", "name" ] Decode.string)
                                (Decode.at [ "presence", "role" ] Decode.string)
                            )
                            value
                in
                case decoded of
                    Ok ( "presence", "AnnabelleLon", "guest" ) ->
                        Expect.pass

                    Ok other ->
                        Expect.fail ("unexpected " ++ Debug.toString other)

                    Err e ->
                        Expect.fail (Decode.errorToString e)
        , test "hostPresent detects remote host role" <|
            \_ ->
                let
                    guestView =
                        [ { peer = "host-id", name = "Banco", role = Just "host", sameTab = False, t = 1 }
                        , { peer = "guest-id", name = "Ospite", role = Just "guest", sameTab = True, t = 2 }
                        ]
                in
                Expect.all
                    [ \_ -> Expect.equal True (Conn.hostPresent guestView)
                    , \_ -> Expect.equal False (Conn.hostPresent lobbyPeers)
                    , \_ ->
                        Expect.equal False
                            (Conn.hostPresent
                                [ { peer = "only-me", name = "Me", role = Just "guest", sameTab = True, t = 1 } ]
                            )
                    ]
                    ()
        ]
