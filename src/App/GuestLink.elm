module App.GuestLink exposing
    ( Outcome(..)
    , checkHostGone
    , handlePeer
    )

{-| Guest online I/O: apply host `st`, peers/host-gone watch, lobby restore.
Route crosses `Outcome` only for the guest role. Peer policy lives in `Online.Presence`.
-}

import Json.Decode as Decode
import Online.Connection as Conn exposing (Event(..))
import Online.GuestMirror as Guest
import Online.HostRules as Host
import Online.Presence as OnlinePresence
import Page.Lobby as Lobby
import Page.Table.Guest as GuestTable
import Settings exposing (Settings)
import Task
import Time



-- OUTCOME


type Outcome msg
    = Stay GuestTable.Model (Cmd GuestTable.Msg) (Cmd msg)
    | BackToLobby Lobby.Model


stay : GuestTable.Model -> Cmd GuestTable.Msg -> Outcome msg
stay model cmd =
    Stay model cmd Cmd.none



-- PEER


handlePeer : GuestTable.Config -> Settings -> Int -> (Int -> msg) -> Decode.Value -> GuestTable.Model -> Outcome msg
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
                    applyPeerOut settings
                        seed
                        guest0
                        (OnlinePresence.handlePeer OnlinePresence.AtGuestTable
                            (peerCtx settings seed hostGoneMsg)
                            (OnlinePresence.WireEvent event)
                            guest0.presence
                        )


handleSt : GuestTable.Config -> Settings -> Int -> Decode.Value -> GuestTable.Model -> Outcome msg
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
                        BackToLobby (closedLobby settings seed guest0 "Tavolo chiuso.")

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


handlePeersWire : Settings -> Int -> (Int -> msg) -> Decode.Value -> GuestTable.Model -> Outcome msg
handlePeersWire settings seed hostGoneMsg value guest0 =
    case Decode.decodeValue Host.decodePeersDelta value of
        Err _ ->
            case Decode.decodeValue Conn.decodePeerEvent value of
                Ok (PeersChanged list) ->
                    applyPeerOut settings
                        seed
                        guest0
                        (OnlinePresence.handlePeer OnlinePresence.AtGuestTable
                            (peerCtx settings seed hostGoneMsg)
                            (OnlinePresence.WireEvent (PeersChanged list))
                            guest0.presence
                        )

                _ ->
                    stay guest0 Cmd.none

        Ok delta ->
            applyPeerOut settings
                seed
                guest0
                (OnlinePresence.handlePeer OnlinePresence.AtGuestTable
                    (peerCtx settings seed hostGoneMsg)
                    (OnlinePresence.PeersDelta delta.peers)
                    guest0.presence
                )


peerCtx : Settings -> Int -> (Int -> msg) -> OnlinePresence.PeerCtx msg
peerCtx settings seed hostGoneMsg =
    { name = Conn.trimDisplayName settings.oname
    , seed = seed
    , hostGoneMsg = hostGoneMsg
    }


applyPeerOut : Settings -> Int -> GuestTable.Model -> OnlinePresence.PeerOut msg -> Outcome msg
applyPeerOut settings seed guest0 out =
    let
        guest1 =
            { guest0 | presence = out.presence }
    in
    case out.intent of
        OnlinePresence.Continue ->
            Stay guest1 Cmd.none out.cmd

        OnlinePresence.RequestPublishPresence ->
            Stay guest1
                (Task.perform (\p -> GuestTable.PublishPresence (toFloat (Time.posixToMillis p))) Time.now)
                out.cmd

        OnlinePresence.ReturnToLobby status ->
            BackToLobby (closedLobby settings seed guest1 status)

        OnlinePresence.ResetLobbySeats ->
            stay guest1 Cmd.none

        OnlinePresence.LobbyClosed ->
            stay guest1 Cmd.none

        OnlinePresence.ApplyMatchPresence ->
            Stay guest1 Cmd.none out.cmd

        OnlinePresence.RetryJoin _ ->
            stay guest1 Cmd.none


checkHostGone : Settings -> Int -> Int -> GuestTable.Model -> Outcome msg
checkHostGone settings seed token guest0 =
    case OnlinePresence.checkGone token guest0.presence of
        OnlinePresence.Ignore ->
            stay guest0 Cmd.none

        OnlinePresence.Disarm presence1 ->
            stay { guest0 | presence = presence1 } Cmd.none

        OnlinePresence.Confirmed presence1 ->
            BackToLobby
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
