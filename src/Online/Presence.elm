module Online.Presence exposing
    ( GoneCheck(..)
    , GuestIntent(..)
    , HostIntent(..)
    , LeaveOp(..)
    , LobbyIntent(..)
    , PeerCtx
    , PeerInput(..)
    , PeerOut
    , Presence
    , applyLocalLeave
    , checkGone
    , clearWatch
    , encodeLeave
    , encodeLeaveAfterClosed
    , handleGuestPeer
    , handleHostPeer
    , handleLobbyPeer
    , idle
    , leaveCmds
    , leaveOp
    , randomCode
    , stepClosed
    )

{-| Online table-room presence record + peer/leave policy.

Peer-event handling and leave wire ops live here; Lobby / HostLink / GuestLink
are thin adapters that consume site-narrow intents. Distinct from
`Domain.Deal` / `Copy` and `Online.Connection`.

-}

import Json.Encode as Encode
import Online.Connection as Conn exposing (Connection, Event(..), Role(..))
import Online.HostRules as Host
import Ports
import Process
import Task



-- MODEL


{-| Presence fields that travel Lobby ↔ Host/Guest Table.
-}
type alias Presence =
    { connection : Connection
    , onlineCode : String
    , onlineStatus : String
    , hostRetries : Int
    , remoteHostId : Maybe String
    , hostGoneArmed : Bool
    , hostGoneCheck : Int
    }


idle : Presence
idle =
    { connection = Conn.idle
    , onlineCode = ""
    , onlineStatus = ""
    , hostRetries = 0
    , remoteHostId = Nothing
    , hostGoneArmed = False
    , hostGoneCheck = 0
    }



-- LEAVE


{-| What leave wire to send for the current connection role.
-}
type LeaveOp
    = NoLeave
    | EmitLeave
    | EmitClosedThenLeave


leaveOp : Connection -> LeaveOp
leaveOp connection =
    case Conn.role connection of
        Just Host ->
            EmitClosedThenLeave

        Just Guest ->
            EmitLeave

        Nothing ->
            -- Non-idle role-less (Left / HostGone) → EmitLeave; Route matches Lobby leave wire.
            if Conn.isIdle connection then
                NoLeave

            else
                EmitLeave


{-| Host leave: closed `st` then deferred `afterClosed` (sends encodeLeaveAfterClosed).
Guest / non-idle: encodeLeave. Idle with no role: none.
-}
leaveCmds : msg -> Connection -> Cmd msg
leaveCmds afterClosed connection =
    case leaveOp connection of
        NoLeave ->
            Cmd.none

        EmitLeave ->
            Ports.peerCmd encodeLeave

        EmitClosedThenLeave ->
            Cmd.batch
                [ Ports.peerCmd Host.encodeClosedSt
                , Task.succeed () |> Task.perform (\_ -> afterClosed)
                ]


{-| Plain leave wire (`op: leave`) for EmitLeave paths.
-}
encodeLeave : Encode.Value
encodeLeave =
    Conn.encodeLeave


{-| Same wire op as `encodeLeave`; name marks HostTable/Lobby leave after closed-st.
-}
encodeLeaveAfterClosed : Encode.Value
encodeLeaveAfterClosed =
    encodeLeave


{-| Local leave: step Leave→Reset (or Reset), clear status/retries/host-gone watch.
-}
applyLocalLeave : Presence -> Presence
applyLocalLeave presence =
    let
        afterLeave =
            case Conn.step Leave presence.connection of
                Just left ->
                    Conn.step Reset left |> Maybe.withDefault Conn.idle

                Nothing ->
                    Conn.step Reset presence.connection |> Maybe.withDefault Conn.idle
    in
    { presence
        | connection = afterLeave
        , onlineStatus = ""
        , hostRetries = 0
        , remoteHostId = Nothing
        , hostGoneArmed = False
        , hostGoneCheck = presence.hostGoneCheck + 1
    }



-- PEER HANDLER


{-| Where the peer event is handled — private; public API is site entry points.
-}
type PeerSite
    = AtLobby
    | AtHostTable
    | AtGuestTable


type alias PeerCtx msg =
    { name : String
    , seed : Int
    , hostGoneMsg : Int -> msg
    }


{-| Decoded peer input: a Connection event, or a peers delta wire (has left/rejoining).
-}
type PeerInput
    = WireEvent Event
    | PeersDelta (List Conn.PeerInfo)


{-| Site-narrow intents — unique constructors (Elm module rule); Continue/Publish/RetryJoin prefixed.
-}
type LobbyIntent
    = LobbyContinue
    | ResetLobbySeats
    | LobbyClosed
    | LobbyPublishPresence
    | LobbyRetryJoin { code : String, name : String }


type HostIntent
    = HostContinue
    | ApplyMatchPresence
    | HostPublishPresence
    | HostRetryJoin { code : String, name : String }


type GuestIntent
    = GuestContinue
    | GuestPublishPresence
    | ReturnToLobby String


type alias PeerOut intent msg =
    { presence : Presence
    , seed : Int
    , cmd : Cmd msg
    , intent : intent
    }


{-| Full lattice used only inside Presence; narrowed at the three public entry points.
-}
type RawIntent
    = Continue
    | ResetLobbySeats_
    | LobbyClosed_
    | ApplyMatchPresence_
    | RequestPublishPresence
    | RetryJoin { code : String, name : String }
    | ReturnToLobby_ String


type alias RawOut msg =
    PeerOut RawIntent msg


stay : Presence -> Int -> RawOut msg
stay presence seed =
    { presence = presence, seed = seed, cmd = Cmd.none, intent = Continue }


handleLobbyPeer : PeerCtx msg -> PeerInput -> Presence -> PeerOut LobbyIntent msg
handleLobbyPeer ctx input presence =
    mapOut toLobbyIntent (handlePeer AtLobby ctx input presence)


handleHostPeer : PeerCtx msg -> PeerInput -> Presence -> PeerOut HostIntent msg
handleHostPeer ctx input presence =
    mapOut toHostIntent (handlePeer AtHostTable ctx input presence)


handleGuestPeer : PeerCtx msg -> PeerInput -> Presence -> PeerOut GuestIntent msg
handleGuestPeer ctx input presence =
    mapOut toGuestIntent (handlePeer AtGuestTable ctx input presence)


mapOut : (a -> b) -> PeerOut a msg -> PeerOut b msg
mapOut f out =
    { presence = out.presence
    , seed = out.seed
    , cmd = out.cmd
    , intent = f out.intent
    }


toLobbyIntent : RawIntent -> LobbyIntent
toLobbyIntent raw =
    case raw of
        Continue ->
            LobbyContinue

        ResetLobbySeats_ ->
            ResetLobbySeats

        LobbyClosed_ ->
            LobbyClosed

        RequestPublishPresence ->
            LobbyPublishPresence

        RetryJoin r ->
            LobbyRetryJoin r

        ApplyMatchPresence_ ->
            LobbyContinue

        ReturnToLobby_ _ ->
            LobbyContinue


toHostIntent : RawIntent -> HostIntent
toHostIntent raw =
    case raw of
        Continue ->
            HostContinue

        ApplyMatchPresence_ ->
            ApplyMatchPresence

        RequestPublishPresence ->
            HostPublishPresence

        RetryJoin r ->
            HostRetryJoin r

        ResetLobbySeats_ ->
            HostContinue

        LobbyClosed_ ->
            HostContinue

        ReturnToLobby_ _ ->
            HostContinue


toGuestIntent : RawIntent -> GuestIntent
toGuestIntent raw =
    case raw of
        Continue ->
            GuestContinue

        RequestPublishPresence ->
            GuestPublishPresence

        ReturnToLobby_ status ->
            ReturnToLobby status

        ResetLobbySeats_ ->
            GuestContinue

        LobbyClosed_ ->
            GuestContinue

        ApplyMatchPresence_ ->
            GuestContinue

        RetryJoin _ ->
            GuestContinue


{-| One peer-event policy for Lobby / Host table / Guest table.
-}
handlePeer : PeerSite -> PeerCtx msg -> PeerInput -> Presence -> RawOut msg
handlePeer site ctx input presence =
    case input of
        PeersDelta peers ->
            handlePeersChanged site ctx True peers presence

        WireEvent event ->
            case event of
                PeersChanged peers ->
                    handlePeersChanged site ctx False peers presence

                JoinFailed err ->
                    handleJoinFailed site ctx err presence

                Leave ->
                    handleLeaveEvent site ctx.seed presence

                Joined peerId ->
                    case Conn.step (Joined peerId) presence.connection of
                        Just lobbyConn ->
                            { presence =
                                { presence
                                    | connection = lobbyConn
                                    , onlineStatus = ""
                                    , hostRetries = 0
                                }
                            , seed = ctx.seed
                            , cmd = Cmd.none
                            , intent = RequestPublishPresence
                            }

                        Nothing ->
                            stay presence ctx.seed

                HostDeparted ->
                    handleClosed site ctx.seed "Il banco ha lasciato la partita." presence

                SnapshotClosed ->
                    handleClosed site ctx.seed "Tavolo chiuso." presence

                _ ->
                    stay presence ctx.seed


handlePeersChanged : PeerSite -> PeerCtx msg -> Bool -> List Conn.PeerInfo -> Presence -> RawOut msg
handlePeersChanged site ctx hasDelta peers presence =
    case Conn.step (PeersChanged peers) presence.connection of
        Nothing ->
            stay presence ctx.seed

        Just next ->
            let
                presence1 =
                    { presence | connection = next }
            in
            case site of
                AtHostTable ->
                    if hasDelta && Conn.isInMatch next then
                        { presence = presence1
                        , seed = ctx.seed
                        , cmd = Cmd.none
                        , intent = ApplyMatchPresence_
                        }

                    else
                        stay presence1 ctx.seed

                AtGuestTable ->
                    let
                        ( presence2, cmd ) =
                            armGone ctx.hostGoneMsg presence1 peers
                    in
                    { presence = presence2, seed = ctx.seed, cmd = cmd, intent = Continue }

                AtLobby ->
                    let
                        ( presence2, cmd ) =
                            armGone ctx.hostGoneMsg presence1 peers
                    in
                    { presence = presence2, seed = ctx.seed, cmd = cmd, intent = Continue }


handleLeaveEvent : PeerSite -> Int -> Presence -> RawOut msg
handleLeaveEvent site seed presence =
    case
        Conn.step Leave presence.connection
            |> Maybe.andThen (Conn.step Reset)
    of
        Nothing ->
            stay presence seed

        Just idleConn ->
            case site of
                AtLobby ->
                    { presence = { presence | connection = idleConn, onlineStatus = "" }
                    , seed = seed
                    , cmd = Cmd.none
                    , intent = ResetLobbySeats_
                    }

                AtHostTable ->
                    stay
                        { presence
                            | connection = idleConn
                            , onlineStatus = ""
                            , hostRetries = 0
                        }
                        seed

                AtGuestTable ->
                    stay
                        { presence
                            | connection = idleConn
                            , onlineStatus = ""
                            , hostRetries = 0
                        }
                        seed


handleJoinFailed : PeerSite -> PeerCtx msg -> String -> Presence -> RawOut msg
handleJoinFailed site ctx err presence =
    case site of
        AtGuestTable ->
            let
                status =
                    joinFailStatus err
            in
            { presence =
                { presence
                    | connection = Conn.idle
                    , onlineStatus = status
                    , hostRetries = 0
                }
            , seed = ctx.seed
            , cmd = Cmd.none
            , intent = ReturnToLobby_ status
            }

        AtLobby ->
            joinFailedRetry ctx err presence

        AtHostTable ->
            joinFailedRetry ctx err presence


joinFailedRetry : PeerCtx msg -> String -> Presence -> RawOut msg
joinFailedRetry ctx err presence =
    case joinRetry (Conn.role presence.connection) err ctx.name ctx.seed presence of
        Retry retry ->
            { presence = retry.presence
            , seed = retry.seed
            , cmd = Cmd.none
            , intent = RetryJoin { code = retry.code, name = retry.name }
            }

        Fail p1 _ ->
            stay p1 ctx.seed


handleClosed : PeerSite -> Int -> String -> Presence -> RawOut msg
handleClosed site seed status presence =
    case site of
        AtHostTable ->
            stay presence seed

        AtLobby ->
            let
                presence1 =
                    clearWatch (stepClosed presence)
                        |> (\p -> { p | onlineStatus = status })
            in
            { presence = presence1
            , seed = seed
            , cmd = Cmd.none
            , intent = LobbyClosed_
            }

        AtGuestTable ->
            let
                presence1 =
                    clearWatch (stepClosed presence)
                        |> (\p -> { p | onlineStatus = status })
            in
            { presence = presence1
            , seed = seed
            , cmd = Cmd.none
            , intent = ReturnToLobby_ status
            }



-- PRESENCE: ARM / CHECK


{-| Guest peer watch: host present → track id + disarm; host missing after known id → arm 5s debounce.
-}
armGone : (Int -> msg) -> Presence -> List Conn.PeerInfo -> ( Presence, Cmd msg )
armGone hostGoneMsg presence peers =
    if Conn.role presence.connection /= Just Guest then
        ( presence, Cmd.none )

    else if Conn.hostPresent peers then
        let
            hid =
                peers
                    |> List.filter (\p -> p.role == Just "host" && not p.sameTab)
                    |> List.head
                    |> Maybe.map .peer
        in
        ( { presence
            | remoteHostId = hid
            , hostGoneArmed = False
            , hostGoneCheck = presence.hostGoneCheck + 1
          }
        , Cmd.none
        )

    else if presence.remoteHostId /= Nothing && not presence.hostGoneArmed then
        let
            token =
                presence.hostGoneCheck + 1
        in
        ( { presence | hostGoneArmed = True, hostGoneCheck = token }
        , Process.sleep 5000 |> Task.perform (\_ -> hostGoneMsg token)
        )

    else
        ( presence, Cmd.none )


type GoneCheck
    = Ignore
    | Disarm Presence
    | Confirmed Presence


{-| After the 5s debounce: stale token → Ignore; host back → Disarm; still gone → Confirmed.
-}
checkGone : Int -> Presence -> GoneCheck
checkGone token presence =
    if token /= presence.hostGoneCheck || not presence.hostGoneArmed then
        Ignore

    else if Conn.hostPresent (Conn.peers presence.connection) then
        Disarm { presence | hostGoneArmed = False }

    else
        Confirmed
            { presence
                | hostGoneArmed = False
                , remoteHostId = Nothing
            }



-- JOIN RETRY


type JoinResult
    = Retry { presence : Presence, seed : Int, code : String, name : String }
    | Fail Presence String


{-| Host "taken" retries (&lt;3) with a new code; otherwise idle + status.
`name` is the display name used for StartJoin / encodeJoin.
-}
joinRetry : Maybe Role -> String -> String -> Int -> Presence -> JoinResult
joinRetry role err name seed0 presence =
    case ( role, err ) of
        ( Just Host, "taken" ) ->
            if presence.hostRetries < 3 then
                let
                    ( code, seed1 ) =
                        randomCode seed0

                    connection =
                        Conn.step (StartJoin Host code name) Conn.idle
                            |> Maybe.withDefault presence.connection
                in
                Retry
                    { presence =
                        { presence
                            | connection = connection
                            , onlineCode = code
                            , onlineStatus = "Mi collego al tavolo…"
                            , hostRetries = presence.hostRetries + 1
                        }
                    , seed = seed1
                    , code = code
                    , name = name
                    }

            else
                Fail
                    { presence
                        | connection = Conn.idle
                        , onlineStatus = "Non riesco a creare il tavolo, riprova tra poco."
                        , hostRetries = 0
                    }
                    "Non riesco a creare il tavolo, riprova tra poco."

        _ ->
            let
                status =
                    joinFailStatus err
            in
            Fail
                { presence
                    | connection = Conn.idle
                    , onlineStatus = status
                    , hostRetries = 0
                }
                status


joinFailStatus : String -> String
joinFailStatus err =
    case err of
        "nohost" ->
            "Nessun tavolo aperto con questo codice. Controlla il codice e che il banco abbia la pagina aperta."

        "taken" ->
            "Codice già in uso, riprova."

        _ ->
            "Non riesco a collegarmi. Controlla la connessione e riprova; se sei su rete mobile, prova col Wi-Fi."


codeAlphabet : String
codeAlphabet =
    "abcdefghjkmnpqrstuvwxyz23456789"


randomCode : Int -> ( String, Int )
randomCode seed0 =
    let
        step : Int -> ( String, Int ) -> ( String, Int )
        step _ ( acc, seed ) =
            let
                n =
                    String.length codeAlphabet

                i =
                    modBy n (abs seed)

                next =
                    seed * 1103515245 + 12345
            in
            ( acc ++ String.slice i (i + 1) codeAlphabet, next )
    in
    List.foldl step ( "", abs seed0 + 1 ) (List.range 1 4)



-- WATCH / CLOSE


{-| Clear host-gone watch fields (bump token so in-flight checks ignore).
-}
clearWatch : Presence -> Presence
clearWatch presence =
    { presence
        | remoteHostId = Nothing
        , hostGoneArmed = False
        , hostGoneCheck = presence.hostGoneCheck + 1
    }


{-| Step connection toward HostGone via HostDeparted or SnapshotClosed; leave unchanged if neither applies.
-}
stepClosed : Presence -> Presence
stepClosed presence =
    case Conn.step HostDeparted presence.connection of
        Just gone ->
            { presence | connection = gone }

        Nothing ->
            case Conn.step SnapshotClosed presence.connection of
                Just gone ->
                    { presence | connection = gone }

                Nothing ->
                    presence
