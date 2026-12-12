module Online.GuestOut exposing
    ( Out(..)
    , checkHostGone
    , handlePeer
    , sessionFromLobby
    )

{-| Guest online I/O: apply host `st`, peers/host-gone watch, lobby restore.
Route crosses `Out` only for the guest role.
-}

import Json.Decode as Decode
import Local.Settings as Settings exposing (Settings)
import Online.Connection as Conn exposing (Event(..), Role(..))
import Online.Guest as Guest
import Online.Host as Host
import Page.Lobby as Lobby
import Page.Table.Guest as GuestTable
import Process
import Task
import Time



-- OUT


type Out msg
    = Stay GuestTable.Model (Cmd GuestTable.Msg) (Cmd msg)
    | ToLobby Lobby.Model



-- SESSION


sessionFromLobby : Lobby.Model -> GuestTable.Session
sessionFromLobby l =
    { connection = l.connection
    , onlineCode = l.onlineCode
    , onlineStatus = l.onlineStatus
    , hostRetries = l.hostRetries
    , remoteHostId = l.remoteHostId
    , hostGoneArmed = l.hostGoneArmed
    , hostGoneCheck = l.hostGoneCheck
    }


sessionFromGuest : GuestTable.Model -> GuestTable.Session
sessionFromGuest =
    GuestTable.sessionOf


stay : GuestTable.Model -> Cmd GuestTable.Msg -> Out msg
stay model cmd =
    Stay model cmd Cmd.none



-- PEER


handlePeer : GuestTable.Config -> Settings -> Int -> (Int -> msg) -> Decode.Value -> GuestTable.Model -> Out msg
handlePeer cfg settings seed hostGoneMsg value guest0 =
    case Decode.decodeValue (Decode.field "t" Decode.string) value of
        Ok "st" ->
            handleSt cfg settings seed value guest0

        Ok "peers" ->
            handlePeersWire settings seed hostGoneMsg value guest0

        Ok "act" ->
            stay guest0 Cmd.none

        _ ->
            case Decode.decodeValue Conn.decodePeerEvent value of
                Err _ ->
                    stay guest0 Cmd.none

                Ok event ->
                    case event of
                        JoinFailed err ->
                            ToLobby
                                (let
                                    l =
                                        closedLobby settings seed guest0 (joinFailStatus err)
                                 in
                                 { l | connection = Conn.idle, hostRetries = 0 }
                                )

                        Joined peerId ->
                            case Conn.step (Joined peerId) guest0.connection of
                                Just lobbyConn ->
                                    stay
                                        (GuestTable.withSession
                                            { connection = lobbyConn
                                            , onlineCode = guest0.onlineCode
                                            , onlineStatus = ""
                                            , hostRetries = 0
                                            , remoteHostId = guest0.remoteHostId
                                            , hostGoneArmed = guest0.hostGoneArmed
                                            , hostGoneCheck = guest0.hostGoneCheck
                                            }
                                            guest0
                                        )
                                        (Task.perform (\p -> GuestTable.PublishPresence (toFloat (Time.posixToMillis p))) Time.now)

                                Nothing ->
                                    stay guest0 Cmd.none

                        PeersChanged list ->
                            case Conn.step (PeersChanged list) guest0.connection of
                                Just next ->
                                    syncWatch hostGoneMsg
                                        (GuestTable.withSession
                                            (let
                                                s =
                                                    GuestTable.sessionOf guest0
                                             in
                                             { s | connection = next }
                                            )
                                            guest0
                                        )
                                        list

                                Nothing ->
                                    stay guest0 Cmd.none

                        Leave ->
                            case
                                Conn.step Leave guest0.connection
                                    |> Maybe.andThen (Conn.step Reset)
                            of
                                Just idleConn ->
                                    stay
                                        (GuestTable.withSession
                                            { connection = idleConn
                                            , onlineCode = guest0.onlineCode
                                            , onlineStatus = ""
                                            , hostRetries = 0
                                            , remoteHostId = guest0.remoteHostId
                                            , hostGoneArmed = guest0.hostGoneArmed
                                            , hostGoneCheck = guest0.hostGoneCheck
                                            }
                                            guest0
                                        )
                                        Cmd.none

                                Nothing ->
                                    stay guest0 Cmd.none

                        HostDeparted ->
                            ToLobby (closedLobby settings seed guest0 "Il banco ha lasciato la partita.")

                        SnapshotClosed ->
                            ToLobby (closedLobby settings seed guest0 "Tavolo chiuso.")

                        _ ->
                            stay guest0 Cmd.none


handleSt : GuestTable.Config -> Settings -> Int -> Decode.Value -> GuestTable.Model -> Out msg
handleSt cfg settings seed value guest0 =
    case Decode.decodeValue Guest.decodeStMsg value of
        Err _ ->
            stay guest0 Cmd.none

        Ok msg ->
            let
                fromHost =
                    case Conn.hostPeer guest0.connection of
                        Just hp ->
                            msg.peer == hp

                        Nothing ->
                            True
            in
            if not fromHost then
                stay guest0 Cmd.none

            else
                case GuestTable.apply msg.snap cfg guest0 of
                    GuestTable.Closed ->
                        ToLobby (closedLobby settings seed guest0 "Tavolo chiuso.")

                    GuestTable.Ignored ->
                        stay guest0 Cmd.none

                    GuestTable.Invalid ->
                        stay guest0 Cmd.none

                    GuestTable.Applied guest1 effects ->
                        let
                            conn1 =
                                if Conn.isLobby guest1.connection then
                                    Conn.step MatchStarted guest1.connection
                                        |> Maybe.withDefault guest1.connection

                                else
                                    guest1.connection

                            guest2 =
                                { guest1
                                    | connection = conn1
                                    , onlineStatus = ""
                                }
                        in
                        stay guest2 (GuestTable.effectsToCmd effects)


handlePeersWire : Settings -> Int -> (Int -> msg) -> Decode.Value -> GuestTable.Model -> Out msg
handlePeersWire _ _ hostGoneMsg value guest0 =
    case Decode.decodeValue Host.decodePeersDelta value of
        Err _ ->
            case Decode.decodeValue Conn.decodePeerEvent value of
                Ok (PeersChanged list) ->
                    case Conn.step (PeersChanged list) guest0.connection of
                        Just next ->
                            syncWatch hostGoneMsg
                                (GuestTable.withSession
                                    (let
                                        s =
                                            GuestTable.sessionOf guest0
                                     in
                                     { s | connection = next }
                                    )
                                    guest0
                                )
                                list

                        Nothing ->
                            stay guest0 Cmd.none

                _ ->
                    stay guest0 Cmd.none

        Ok delta ->
            case Conn.step (PeersChanged delta.peers) guest0.connection of
                Nothing ->
                    stay guest0 Cmd.none

                Just conn1 ->
                    syncWatch hostGoneMsg
                        (GuestTable.withSession
                            (let
                                s =
                                    GuestTable.sessionOf guest0
                             in
                             { s | connection = conn1 }
                            )
                            guest0
                        )
                        delta.peers


syncWatch : (Int -> msg) -> GuestTable.Model -> List Conn.PeerInfo -> Out msg
syncWatch hostGoneMsg guest0 peers =
    if Conn.role guest0.connection /= Just Guest then
        stay guest0 Cmd.none

    else if Conn.hostPresent peers then
        let
            hid =
                peers
                    |> List.filter (\p -> p.role == Just "host" && not p.sameTab)
                    |> List.head
                    |> Maybe.map .peer
        in
        stay
            (GuestTable.withSession
                { connection = guest0.connection
                , onlineCode = guest0.onlineCode
                , onlineStatus = guest0.onlineStatus
                , hostRetries = guest0.hostRetries
                , remoteHostId = hid
                , hostGoneArmed = False
                , hostGoneCheck = guest0.hostGoneCheck + 1
                }
                guest0
            )
            Cmd.none

    else if guest0.remoteHostId /= Nothing && not guest0.hostGoneArmed then
        let
            token =
                guest0.hostGoneCheck + 1
        in
        Stay
            (GuestTable.withSession
                { connection = guest0.connection
                , onlineCode = guest0.onlineCode
                , onlineStatus = guest0.onlineStatus
                , hostRetries = guest0.hostRetries
                , remoteHostId = guest0.remoteHostId
                , hostGoneArmed = True
                , hostGoneCheck = token
                }
                guest0
            )
            Cmd.none
            (Process.sleep 5000 |> Task.perform (\_ -> hostGoneMsg token))

    else
        stay guest0 Cmd.none


checkHostGone : Settings -> Int -> Int -> GuestTable.Model -> Out msg
checkHostGone settings seed token guest0 =
    if token /= guest0.hostGoneCheck || not guest0.hostGoneArmed then
        stay guest0 Cmd.none

    else if Conn.hostPresent (Conn.peers guest0.connection) then
        stay { guest0 | hostGoneArmed = False } Cmd.none

    else
        ToLobby
            (closedLobby settings
                seed
                { guest0
                    | hostGoneArmed = False
                    , remoteHostId = Nothing
                }
                "Il banco ha lasciato la partita."
            )



-- LOBBY


closedLobby : Settings -> Int -> GuestTable.Model -> String -> Lobby.Model
closedLobby settings seed guestModel status =
    let
        wire =
            sessionFromGuest guestModel

        lobby0 =
            Lobby.init { oname = settings.oname, seed = seed }

        conn =
            case Conn.step HostDeparted wire.connection of
                Just gone ->
                    gone

                Nothing ->
                    case Conn.step SnapshotClosed wire.connection of
                        Just gone ->
                            gone

                        Nothing ->
                            wire.connection
    in
    { lobby0
        | connection = conn
        , onlineStatus = status
        , onlineCode = wire.onlineCode
        , hostGoneCheck = wire.hostGoneCheck + 1
        , remoteHostId = Nothing
        , hostGoneArmed = False
        , guest = Guest.init
    }


joinFailStatus : String -> String
joinFailStatus err =
    case err of
        "nohost" ->
            "Nessun tavolo aperto con questo codice. Controlla il codice e che il banco abbia la pagina aperta."

        "taken" ->
            "Codice già in uso, riprova."

        _ ->
            "Non riesco a collegarmi. Controlla la connessione e riprova; se sei su rete mobile, prova col Wi-Fi."
