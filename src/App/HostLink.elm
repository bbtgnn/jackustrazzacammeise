module App.HostLink exposing
    ( handlePeer
    , heartbeat
    , leaveCmds
    )

{-| Host-authoritative online I/O: leave, peer wire decode, presence, heartbeat.
Begin/rematch recipes live on Lobby/Over Intents; act / presence-delta Commit in `Page.Table.Host`.
-}

import Json.Decode as Decode
import Online.Connection as Conn exposing (Event(..), Role(..))
import Online.HostRules as Host
import Online.Presence as OnlinePresence
import Page.Table.Host as HostTable
import Ports
import Settings exposing (Settings)
import Task
import Time



-- LEAVE


leaveCmds : Conn.Connection -> Cmd HostTable.Msg
leaveCmds connection =
    OnlinePresence.leaveCmds HostTable.PeerLeaveAfterClosed connection



-- HEARTBEAT


heartbeat : HostTable.Config -> Float -> HostTable.Model -> Maybe ( HostTable.Model, Cmd HostTable.Msg )
heartbeat cfg nowMs host0 =
    if Conn.role host0.presence.connection /= Just Host then
        Nothing

    else if host0.host.lastSent == 0 || nowMs - host0.host.lastSent > 900 then
        Just (HostTable.effectsToCmd cfg host0 [ HostTable.Broadcast ])

    else
        Nothing



-- PEER


handlePeer : HostTable.Config -> Settings -> Decode.Value -> HostTable.Model -> ( HostTable.Model, Cmd HostTable.Msg )
handlePeer cfg settings value host0 =
    case Decode.decodeValue (Decode.field "t" Decode.string) value of
        Ok "act" ->
            case Decode.decodeValue Host.decodeActMsg value of
                Ok msg ->
                    HostTable.applyAct cfg msg.peer msg.action host0

                Err _ ->
                    ( host0, Cmd.none )

        Ok "peers" ->
            handlePeersWire cfg settings value host0

        Ok "st" ->
            ( host0, Cmd.none )

        _ ->
            case Decode.decodeValue Conn.decodePeerEvent value of
                Err _ ->
                    ( host0, Cmd.none )

                Ok event ->
                    applyPeerOut cfg
                        Nothing
                        host0
                        (OnlinePresence.handleHostPeer
                            (peerCtx settings host0)
                            (OnlinePresence.WireEvent event)
                            host0.presence
                        )


handlePeersWire : HostTable.Config -> Settings -> Decode.Value -> HostTable.Model -> ( HostTable.Model, Cmd HostTable.Msg )
handlePeersWire cfg settings value host0 =
    case Decode.decodeValue Host.decodePeersDelta value of
        Err _ ->
            case Decode.decodeValue Conn.decodePeerEvent value of
                Ok (PeersChanged list) ->
                    applyPeerOut cfg
                        Nothing
                        host0
                        (OnlinePresence.handleHostPeer
                            (peerCtx settings host0)
                            (OnlinePresence.WireEvent (PeersChanged list))
                            host0.presence
                        )

                _ ->
                    ( host0, Cmd.none )

        Ok delta ->
            applyPeerOut cfg
                (Just { left = delta.left, rejoining = delta.rejoining })
                host0
                (OnlinePresence.handleHostPeer
                    (peerCtx settings host0)
                    (OnlinePresence.PeersDelta delta.peers)
                    host0.presence
                )


peerCtx : Settings -> HostTable.Model -> OnlinePresence.PeerCtx HostTable.Msg
peerCtx settings host0 =
    { name = displayName settings
    , seed = host0.seed
    , hostGoneMsg = \_ -> HostTable.PeerLeaveAfterClosed
    }


type alias PresenceDelta =
    { left : List String
    , rejoining : List { peer : String, name : String, sameTab : Bool }
    }


applyPeerOut :
    HostTable.Config
    -> Maybe PresenceDelta
    -> HostTable.Model
    -> OnlinePresence.PeerOut OnlinePresence.HostIntent HostTable.Msg
    -> ( HostTable.Model, Cmd HostTable.Msg )
applyPeerOut cfg maybeDelta host0 out =
    let
        host1 =
            { host0 | presence = out.presence, seed = out.seed }
    in
    case out.intent of
        OnlinePresence.HostContinue ->
            ( host1, out.cmd )

        OnlinePresence.HostPublishPresence ->
            ( host1
            , Cmd.batch
                [ out.cmd
                , Task.perform (\p -> HostTable.PublishPresence (toFloat (Time.posixToMillis p))) Time.now
                ]
            )

        OnlinePresence.HostRetryJoin { code, name } ->
            ( host1, Ports.peerCmd (Conn.encodeJoin Host code name) )

        OnlinePresence.ApplyMatchPresence ->
            case maybeDelta of
                Just delta ->
                    let
                        ( h2, cmd ) =
                            HostTable.applyPresence cfg delta.left delta.rejoining host1
                    in
                    ( h2, Cmd.batch [ out.cmd, cmd ] )

                Nothing ->
                    ( host1, out.cmd )



-- HELPERS


displayName : Settings -> String
displayName settings =
    Conn.trimDisplayName settings.oname
