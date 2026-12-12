module App.HostLink exposing
    ( beginFromLobby
    , handlePeer
    , heartbeat
    , leaveCmds
    , rematch
    )

{-| Host-authoritative online I/O: begin/rematch/leave, peer wire decode, presence, heartbeat.
Act / presence-delta Commit live in `Page.Table.Host`; peer/leave policy in `Online.Presence`.
-}

import Domain.Match as Match
import Json.Decode as Decode
import Online.Connection as Conn exposing (Event(..), Role(..))
import Online.HostRules as Host
import Online.Presence as OnlinePresence
import Page.Lobby as Lobby
import Page.Table.Host as HostTable
import Ports
import Settings exposing (Settings)
import Task
import Time



-- BEGIN / REMATCH / LEAVE


beginFromLobby : HostTable.Config -> Lobby.Model -> Settings -> Result String ( HostTable.Model, Cmd HostTable.Msg )
beginFromLobby cfg lobby settings =
    if Conn.role lobby.presence.connection /= Just Host || not (Conn.isInMatch lobby.presence.connection) then
        Err ""

    else
        let
            peers =
                Conn.peers lobby.presence.connection

            me =
                peers
                    |> List.filter .sameTab
                    |> List.head
                    |> Maybe.map .peer

            plans =
                Host.lobbySeatPlans
                    { me = me
                    , myName = displayName settings
                    , peers = peers
                    , cpuCount = lobby.host.cpuFill
                    , cpuNames = Settings.cpuNames
                    }

            n =
                List.length plans
        in
        if n < 2 then
            Err "Servono almeno 2 posti al tavolo."

        else
            let
                presence =
                    let
                        p =
                            lobby.presence
                    in
                    { p | onlineStatus = "" }

                bindings =
                    Host.bindingsFromPlans plans

                ( host0, effects ) =
                    HostTable.begin cfg
                        { plans = plans
                        , seed = lobby.seed
                        , minSeconds = settings.min
                        , scheduleId = 0
                        , fxGen = 0
                        }
                        presence
                        bindings
                        lobby.host.cpuFill
            in
            Ok (HostTable.effectsToCmd cfg host0 effects)


rematch : HostTable.Config -> Settings -> Int -> HostTable.Model -> ( HostTable.Model, Cmd HostTable.Msg )
rematch cfg settings seed host0 =
    let
        present =
            Conn.peers host0.presence.connection |> List.map .peer

        plans =
            Host.rematchPlans
                (List.map .name (Match.seats host0.pacing.match))
                host0.host.bindings
                (Match.seats host0.pacing.match)
                present

        bindings =
            Host.bindingsFromPlans plans

        ( host1, effects ) =
            HostTable.rematch cfg
                { plans = plans
                , seed = seed
                , minSeconds = settings.min
                , scheduleId = host0.pacing.scheduleId
                , fxGen = host0.pacing.fxGen
                }
                host0.presence
                bindings
                host0.host.cpuFill
                host0
    in
    HostTable.effectsToCmd cfg host1 effects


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
                        (OnlinePresence.handlePeer OnlinePresence.AtHostTable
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
                        (OnlinePresence.handlePeer OnlinePresence.AtHostTable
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
                (OnlinePresence.handlePeer OnlinePresence.AtHostTable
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
    -> OnlinePresence.PeerOut HostTable.Msg
    -> ( HostTable.Model, Cmd HostTable.Msg )
applyPeerOut cfg maybeDelta host0 out =
    let
        host1 =
            { host0 | presence = out.presence, seed = out.seed }
    in
    case out.intent of
        OnlinePresence.Continue ->
            ( host1, out.cmd )

        OnlinePresence.RequestPublishPresence ->
            ( host1
            , Cmd.batch
                [ out.cmd
                , Task.perform (\p -> HostTable.PublishPresence (toFloat (Time.posixToMillis p))) Time.now
                ]
            )

        OnlinePresence.RetryJoin { code, name } ->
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

        OnlinePresence.ResetLobbySeats ->
            ( host1, out.cmd )

        OnlinePresence.LobbyClosed ->
            ( host1, out.cmd )

        OnlinePresence.ReturnToLobby _ ->
            ( host1, out.cmd )



-- HELPERS


displayName : Settings -> String
displayName settings =
    Conn.trimDisplayName settings.oname
