module Online.PresenceTest exposing (tests)

{-| Characterisation of peer-event + leave policy consolidated in Online.Presence.

Behaviours locked before S6 merge:

1.  Leave at Lobby → ResetLobbySeats; Lobby.applyPeerOut maps that to Host.init / Guest.init
    (see PageLobby "peer Leave resets host/guest seats")
2.  PeersChanged: guest/lobby arms host-gone; host applies match presence only when InMatch + delta
3.  JoinFailed: Lobby/Host retries via joinRetry; guest → ReturnToLobby

-}

import Expect
import Online.Connection as Conn exposing (Event(..), Role(..))
import Online.Presence as Presence
import Test exposing (Test, describe, test)


lobbyPeers : List Conn.PeerInfo
lobbyPeers =
    [ { peer = "host-id", name = "Banco", role = Just "host", sameTab = True, t = 1 }
    , { peer = "guest-id", name = "Ospite", role = Just "guest", sameTab = False, t = 2 }
    ]


guestOnlyPeers : List Conn.PeerInfo
guestOnlyPeers =
    [ { peer = "guest-id", name = "Ospite", role = Just "guest", sameTab = True, t = 2 } ]


hostLobbyPresence : Presence.Presence
hostLobbyPresence =
    presenceFrom
        (Conn.idle
            |> Conn.step (StartJoin Host "ab12" "Giò")
            |> Maybe.andThen (Conn.step (Joined "host-id"))
            |> Maybe.andThen (Conn.step (PeersChanged lobbyPeers))
        )


hostInMatchPresence : Presence.Presence
hostInMatchPresence =
    presenceFrom
        (Conn.idle
            |> Conn.step (StartJoin Host "ab12" "Giò")
            |> Maybe.andThen (Conn.step (Joined "host-id"))
            |> Maybe.andThen (Conn.step (PeersChanged lobbyPeers))
            |> Maybe.andThen (Conn.step MatchStarted)
        )


guestLobbyPresence : Presence.Presence
guestLobbyPresence =
    let
        p =
            presenceFrom
                (Conn.idle
                    |> Conn.step (StartJoin Guest "ab12" "Anna")
                    |> Maybe.andThen (Conn.step (Joined "guest-id"))
                    |> Maybe.andThen (Conn.step (PeersChanged lobbyPeers))
                )
    in
    { p | remoteHostId = Just "host-id" }


hostJoiningPresence : Presence.Presence
hostJoiningPresence =
    presenceFrom (Conn.step (StartJoin Host "ab12" "Giò") Conn.idle)


guestJoiningPresence : Presence.Presence
guestJoiningPresence =
    presenceFrom (Conn.step (StartJoin Guest "zzzz" "Anna") Conn.idle)


presenceFrom : Maybe Conn.Connection -> Presence.Presence
presenceFrom maybeConn =
    let
        p =
            Presence.idle
    in
    { p | connection = Maybe.withDefault Conn.idle maybeConn }


ctx : Presence.PeerCtx ()
ctx =
    { name = "Giò", seed = 42, hostGoneMsg = \_ -> () }


tests : Test
tests =
    describe "Online.Presence peer + leave"
        [ leaveTests
        , peersChangedTests
        , joinFailedTests
        ]


leaveTests : Test
leaveTests =
    describe "1. Leave"
        [ test "Lobby peer Leave → ResetLobbySeats (Lobby maps to Host.init/Guest.init) and idles" <|
            \_ ->
                let
                    out =
                        Presence.handlePeer Presence.AtLobby ctx (Presence.WireEvent Leave) hostLobbyPresence
                in
                Expect.all
                    [ \_ -> Expect.equal Presence.ResetLobbySeats out.intent
                    , \_ -> Expect.equal True (Conn.isIdle out.presence.connection)
                    , \_ -> Expect.equal "" out.presence.onlineStatus
                    ]
                    ()
        , test "leaveOp: Host → EmitClosedThenLeave; Guest → EmitLeave; Idle → NoLeave" <|
            \_ ->
                Expect.all
                    [ \_ ->
                        Expect.equal Presence.EmitClosedThenLeave
                            (Presence.leaveOp hostLobbyPresence.connection)
                    , \_ ->
                        Expect.equal Presence.EmitLeave
                            (Presence.leaveOp guestLobbyPresence.connection)
                    , \_ ->
                        Expect.equal Presence.NoLeave
                            (Presence.leaveOp Conn.idle)
                    ]
                    ()
        , test "leaveOp: Left/HostGone (Nothing + non-idle) → EmitLeave" <|
            \_ ->
                let
                    leftConn =
                        hostLobbyPresence.connection
                            |> Conn.step Leave
                            |> Maybe.withDefault Conn.idle

                    goneConn =
                        guestLobbyPresence.connection
                            |> Conn.step HostDeparted
                            |> Maybe.withDefault Conn.idle
                in
                Expect.all
                    [ \_ -> Expect.equal True (Conn.isLeft leftConn)
                    , \_ -> Expect.equal Nothing (Conn.role leftConn)
                    , \_ -> Expect.equal Presence.EmitLeave (Presence.leaveOp leftConn)
                    , \_ -> Expect.equal True (Conn.isHostGone goneConn)
                    , \_ -> Expect.equal Nothing (Conn.role goneConn)
                    , \_ -> Expect.equal Presence.EmitLeave (Presence.leaveOp goneConn)
                    ]
                    ()
        , test "applyLocalLeave clears status, retries, and host-gone watch" <|
            \_ ->
                let
                    armed =
                        { guestLobbyPresence
                            | onlineStatus = "x"
                            , hostRetries = 2
                            , hostGoneArmed = True
                            , remoteHostId = Just "host-id"
                        }

                    after =
                        Presence.applyLocalLeave armed
                in
                Expect.all
                    [ \_ -> Expect.equal True (Conn.isIdle after.connection)
                    , \_ -> Expect.equal "" after.onlineStatus
                    , \_ -> Expect.equal 0 after.hostRetries
                    , \_ -> Expect.equal Nothing after.remoteHostId
                    , \_ -> Expect.equal False after.hostGoneArmed
                    , \_ -> Expect.equal (armed.hostGoneCheck + 1) after.hostGoneCheck
                    ]
                    ()
        ]


peersChangedTests : Test
peersChangedTests =
    describe "2. PeersChanged"
        [ test "Guest arms host-gone when known host disappears" <|
            \_ ->
                let
                    out =
                        Presence.handlePeer Presence.AtGuestTable
                            ctx
                            (Presence.WireEvent (PeersChanged guestOnlyPeers))
                            guestLobbyPresence
                in
                Expect.all
                    [ \_ -> Expect.equal Presence.Continue out.intent
                    , \_ -> Expect.equal True out.presence.hostGoneArmed
                    , \_ -> Expect.equal (guestLobbyPresence.hostGoneCheck + 1) out.presence.hostGoneCheck
                    ]
                    ()
        , test "Lobby arms host-gone like guest watch" <|
            \_ ->
                let
                    out =
                        Presence.handlePeer Presence.AtLobby
                            ctx
                            (Presence.WireEvent (PeersChanged guestOnlyPeers))
                            guestLobbyPresence
                in
                Expect.equal True out.presence.hostGoneArmed
        , test "Host InMatch + peers delta → ApplyMatchPresence" <|
            \_ ->
                let
                    out =
                        Presence.handlePeer Presence.AtHostTable
                            ctx
                            (Presence.PeersDelta lobbyPeers)
                            hostInMatchPresence
                in
                Expect.all
                    [ \_ -> Expect.equal Presence.ApplyMatchPresence out.intent
                    , \_ -> Expect.equal True (Conn.isInMatch out.presence.connection)
                    ]
                    ()
        , test "Host Lobby (not InMatch) + peers delta → Continue, no ApplyMatchPresence" <|
            \_ ->
                let
                    out =
                        Presence.handlePeer Presence.AtHostTable
                            ctx
                            (Presence.PeersDelta lobbyPeers)
                            hostLobbyPresence
                in
                Expect.all
                    [ \_ -> Expect.equal Presence.Continue out.intent
                    , \_ -> Expect.equal True (Conn.isLobby out.presence.connection)
                    ]
                    ()
        , test "Host InMatch + plain PeersChanged event → Continue (no delta apply)" <|
            \_ ->
                let
                    out =
                        Presence.handlePeer Presence.AtHostTable
                            ctx
                            (Presence.WireEvent (PeersChanged lobbyPeers))
                            hostInMatchPresence
                in
                Expect.equal Presence.Continue out.intent
        ]


joinFailedTests : Test
joinFailedTests =
    describe "3. JoinFailed"
        [ test "Lobby Host 'taken' retries with new code (RetryJoin)" <|
            \_ ->
                let
                    out =
                        Presence.handlePeer Presence.AtLobby
                            ctx
                            (Presence.WireEvent (JoinFailed "taken"))
                            hostJoiningPresence
                in
                case out.intent of
                    Presence.RetryJoin { code, name } ->
                        Expect.all
                            [ \_ -> Expect.equal 4 (String.length code)
                            , \_ -> Expect.equal "Giò" name
                            , \_ -> Expect.equal True (Conn.isJoining out.presence.connection)
                            , \_ -> Expect.equal 1 out.presence.hostRetries
                            , \_ -> Expect.equal True (out.seed /= 42)
                            ]
                            ()

                    other ->
                        Expect.fail ("expected RetryJoin, got " ++ Debug.toString other)
        , test "Guest JoinFailed → ReturnToLobby with fail status" <|
            \_ ->
                let
                    out =
                        Presence.handlePeer Presence.AtGuestTable
                            { ctx | name = "Anna" }
                            (Presence.WireEvent (JoinFailed "nohost"))
                            guestJoiningPresence
                in
                case out.intent of
                    Presence.ReturnToLobby status ->
                        Expect.all
                            [ \_ ->
                                Expect.equal
                                    "Nessun tavolo aperto con questo codice. Controlla il codice e che il banco abbia la pagina aperta."
                                    status
                            , \_ -> Expect.equal True (Conn.isIdle out.presence.connection)
                            , \_ -> Expect.equal 0 out.presence.hostRetries
                            ]
                            ()

                    other ->
                        Expect.fail ("expected ReturnToLobby, got " ++ Debug.toString other)
        ]
