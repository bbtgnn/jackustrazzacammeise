module App.GuestLink exposing
    ( Out(..)
    , checkHostGone
    , handlePeer
    )

{-| Guest online I/O: apply host `st`, peers/host-gone watch, lobby restore.
Route crosses `Out` only for the guest role. Presence policy lives in `Online.Presence`.
-}

import Json.Decode as Decode
import Online.Connection as Conn exposing (Event(..))
import Online.Guest as Guest
import Online.Host as Host
import Online.Presence as OnlinePresence
import Page.Lobby as Lobby
import Page.Table.Guest as GuestTable
import Settings exposing (Settings)
import Task
import Time



-- OUT


type Out msg
    = Stay GuestTable.Model (Cmd GuestTable.Msg) (Cmd msg)
    | ToLobby Lobby.Model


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
            handlePeersWire hostGoneMsg value guest0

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
                                        closedLobby settings seed guest0 (OnlinePresence.joinFailStatus err)

                                    p =
                                        l.presence
                                 in
                                 { l | presence = { p | connection = Conn.idle, hostRetries = 0 } }
                                )

                        Joined peerId ->
                            case Conn.step (Joined peerId) guest0.presence.connection of
                                Just lobbyConn ->
                                    stay
                                        (mapGuestPresence
                                            (\p ->
                                                { p
                                                    | connection = lobbyConn
                                                    , onlineStatus = ""
                                                    , hostRetries = 0
                                                }
                                            )
                                            guest0
                                        )
                                        (Task.perform (\p -> GuestTable.PublishPresence (toFloat (Time.posixToMillis p))) Time.now)

                                Nothing ->
                                    stay guest0 Cmd.none

                        PeersChanged list ->
                            case Conn.step (PeersChanged list) guest0.presence.connection of
                                Just next ->
                                    syncWatch hostGoneMsg (mapGuestPresence (\p -> { p | connection = next }) guest0) list

                                Nothing ->
                                    stay guest0 Cmd.none

                        Leave ->
                            case
                                Conn.step Leave guest0.presence.connection
                                    |> Maybe.andThen (Conn.step Reset)
                            of
                                Just idleConn ->
                                    stay
                                        (mapGuestPresence
                                            (\p ->
                                                { p
                                                    | connection = idleConn
                                                    , onlineStatus = ""
                                                    , hostRetries = 0
                                                }
                                            )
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
                    case Conn.hostPeer guest0.presence.connection of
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
                                if Conn.isLobby guest1.presence.connection then
                                    Conn.step MatchStarted guest1.presence.connection
                                        |> Maybe.withDefault guest1.presence.connection

                                else
                                    guest1.presence.connection

                            guest2 =
                                mapGuestPresence (\p -> { p | connection = conn1, onlineStatus = "" }) guest1
                        in
                        stay guest2 (GuestTable.effectsToCmd effects)


handlePeersWire : (Int -> msg) -> Decode.Value -> GuestTable.Model -> Out msg
handlePeersWire hostGoneMsg value guest0 =
    case Decode.decodeValue Host.decodePeersDelta value of
        Err _ ->
            case Decode.decodeValue Conn.decodePeerEvent value of
                Ok (PeersChanged list) ->
                    case Conn.step (PeersChanged list) guest0.presence.connection of
                        Just next ->
                            syncWatch hostGoneMsg (mapGuestPresence (\p -> { p | connection = next }) guest0) list

                        Nothing ->
                            stay guest0 Cmd.none

                _ ->
                    stay guest0 Cmd.none

        Ok delta ->
            case Conn.step (PeersChanged delta.peers) guest0.presence.connection of
                Nothing ->
                    stay guest0 Cmd.none

                Just conn1 ->
                    syncWatch hostGoneMsg (mapGuestPresence (\p -> { p | connection = conn1 }) guest0) delta.peers


syncWatch : (Int -> msg) -> GuestTable.Model -> List Conn.PeerInfo -> Out msg
syncWatch hostGoneMsg guest0 peers =
    let
        ( presence1, rootCmd ) =
            OnlinePresence.armGone hostGoneMsg guest0.presence peers
    in
    Stay { guest0 | presence = presence1 } Cmd.none rootCmd


checkHostGone : Settings -> Int -> Int -> GuestTable.Model -> Out msg
checkHostGone settings seed token guest0 =
    case OnlinePresence.checkGone token guest0.presence of
        OnlinePresence.Ignore ->
            stay guest0 Cmd.none

        OnlinePresence.Disarm presence1 ->
            stay { guest0 | presence = presence1 } Cmd.none

        OnlinePresence.Confirmed presence1 ->
            ToLobby
                (closedLobby settings
                    seed
                    { guest0 | presence = presence1 }
                    "Il banco ha lasciato la partita."
                )



-- LOBBY


mapGuestPresence : (OnlinePresence.Presence -> OnlinePresence.Presence) -> GuestTable.Model -> GuestTable.Model
mapGuestPresence f guest0 =
    let
        p =
            guest0.presence
    in
    { guest0 | presence = f p }


closedLobby : Settings -> Int -> GuestTable.Model -> String -> Lobby.Model
closedLobby settings seed guestModel status =
    let
        wire =
            OnlinePresence.clearWatch (OnlinePresence.stepClosed guestModel.presence)
    in
    let
        lobby0 =
            Lobby.init { oname = settings.oname, seed = seed }
    in
    { lobby0
        | presence =
            { wire
                | onlineStatus = status
            }
        , guest = Guest.init
    }
