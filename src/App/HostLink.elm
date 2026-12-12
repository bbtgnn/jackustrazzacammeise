module App.HostLink exposing
    ( beginFromLobby
    , handlePeer
    , heartbeat
    , leaveCmds
    , rematch
    )

{-| Host-authoritative online I/O: begin/rematch/leave, peer acts, presence, heartbeat.
Peer/leave policy lives in `Online.Presence`.
-}

import Copy
import Domain.Match as Match
import Json.Decode as Decode
import Online.Connection as Conn exposing (Event(..), Role(..))
import Online.HostRules as Host
import Online.Presence as OnlinePresence
import Online.Protocol as Protocol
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
                host0.bindings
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
                host0.cpuFill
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

    else if host0.lastSent == 0 || nowMs - host0.lastSent > 900 then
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
                    handleAct cfg msg.peer msg.action host0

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
                            applyPresence cfg delta.left delta.rejoining host1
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


handleAct : HostTable.Config -> String -> Protocol.Action -> HostTable.Model -> ( HostTable.Model, Cmd HostTable.Msg )
handleAct cfg peer action host0 =
    case Host.seatForPeer peer host0.bindings host0.pacing.match of
        Nothing ->
            ( host0, Cmd.none )

        Just seat ->
            let
                intent =
                    Host.interpretAct action
                        { seat = seat
                        , waiting = Match.isWaiting host0.pacing.match
                        , next = Match.nextSeat host0.pacing.match
                        , waitSeq = host0.waitSeq
                        , promptSeat = Match.promptSeat host0.pacing.match
                        }
            in
            case intent of
                Host.Ignore ->
                    ( host0, Cmd.none )

                Host.DoTap ->
                    if host0.pacing.paused || host0.pacing.menuOpen || Match.isOver host0.pacing.match then
                        ( host0, Cmd.none )

                    else
                        HostTable.update HostTable.HumanTap cfg host0

                Host.DoAnswer ans ->
                    HostTable.update (HostTable.Answer ans) cfg host0

                Host.DoPause ->
                    if host0.pacing.paused || Match.isOver host0.pacing.match || host0.pacing.menuOpen then
                        ( host0, Cmd.none )

                    else
                        HostTable.update (HostTable.PauseMenu { pauseSeat = seat }) cfg host0

                Host.DoResume ->
                    if host0.pacing.paused && host0.pauseSeat == seat then
                        HostTable.update (HostTable.Resume False) cfg host0

                    else
                        ( host0, Cmd.none )

                Host.DoAuto on ->
                    let
                        bindings1 =
                            List.indexedMap
                                (\i b ->
                                    if i == seat then
                                        { b | auto = on }

                                    else
                                        b
                                )
                                host0.bindings

                        nm =
                            Copy.seatName host0.pacing.match seat

                        pacing0 =
                            host0.pacing

                        logged =
                            { host0
                                | bindings = bindings1
                                , pacing =
                                    { pacing0
                                        | log =
                                            Copy.pushLog
                                                (if on then
                                                    nm ++ ": autoplay attivo."

                                                 else
                                                    nm ++ ": autoplay spento."
                                                )
                                                pacing0.log
                                    }
                            }
                    in
                    if on then
                        case HostTable.step HostTable.AutoKick cfg logged of
                            ( _, [] ) ->
                                HostTable.effectsToCmd cfg logged [ HostTable.Broadcast ]

                            ( host1, effects ) ->
                                HostTable.effectsToCmd cfg host1 effects

                    else
                        HostTable.effectsToCmd cfg logged [ HostTable.Broadcast ]


applyPresence : HostTable.Config -> List String -> List { peer : String, name : String, sameTab : Bool } -> HostTable.Model -> ( HostTable.Model, Cmd HostTable.Msg )
applyPresence cfg left rejoining host0 =
    let
        afterLeft =
            List.foldl
                (\peerId acc ->
                    case Host.seatLeft peerId acc.bindings acc.match of
                        Nothing ->
                            acc

                        Just out ->
                            { bindings = out.bindings
                            , match = out.match
                            , logs = Copy.pushLog out.log acc.logs
                            , needResolve = acc.needResolve || out.resolvePrompt
                            , needClear = acc.needClear || out.clearWait
                            }
                )
                { bindings = host0.bindings
                , match = host0.pacing.match
                , logs = host0.pacing.log
                , needResolve = False
                , needClear = False
                }
                left

        afterBack =
            List.foldl
                (\info ( bindings, match, logs ) ->
                    case Host.seatBack info bindings match of
                        Nothing ->
                            ( bindings, match, logs )

                        Just out ->
                            let
                                nm =
                                    Copy.seatName out.match out.seat
                            in
                            ( out.bindings, out.match, Copy.pushLog (nm ++ " è tornato al tavolo.") logs )
                )
                ( afterLeft.bindings, afterLeft.match, afterLeft.logs )
                rejoining

        ( b2, m2, logs2 ) =
            afterBack

        m3 =
            if afterLeft.needResolve then
                Match.autoResolve m2

            else
                m2

        m4 =
            if afterLeft.needClear then
                { m3 | waiting = False }

            else
                m3

        pacing0 =
            host0.pacing

        host1 =
            { host0
                | bindings = b2
                , pacing = { pacing0 | match = m2, log = logs2 }
            }

        reschedule =
            afterLeft.needResolve || afterLeft.needClear
    in
    if b2 /= host0.bindings || m4 /= host0.pacing.match then
        let
            ( host2, effects ) =
                HostTable.step (HostTable.Commit m4 reschedule) cfg host1
        in
        HostTable.effectsToCmd cfg host2 effects

    else
        ( host1, Cmd.none )



-- HELPERS


displayName : Settings -> String
displayName settings =
    Conn.trimDisplayName settings.oname
