module Online.Runtime exposing
    ( GuestOut(..)
    , HostOut(..)
    , beginFromLobby
    , checkGuestHostGone
    , guestClosedLobby
    , handleGuestPeer
    , handleHostPeer
    , hostHeartbeat
    , leaveCmds
    , rematchHost
    , restoreLobby
    , sessionFromLobby
    )

{-| Host/Guest peer runtime outside Main: acts, presence, st, leave, rematch, heartbeat.
-}

import Domain.Match as Match
import Json.Decode as Decode
import Local.Session as Session
import Local.Settings as Settings exposing (Settings)
import Online.Connection as Conn exposing (Event(..), Role(..))
import Online.Guest as Guest
import Online.Host as Host
import Online.Protocol as Protocol
import Page.Lobby as Lobby
import Page.Table.Guest as GuestTable
import Page.Table.Host as HostTable
import Ports
import Process
import Task
import Time



-- OUT


type HostOut
    = HostStay HostTable.Model (Cmd HostTable.Msg)


type GuestOut msg
    = GuestStay GuestTable.Model (Cmd GuestTable.Msg) (Cmd msg)
    | GuestToLobby Lobby.Model



-- SESSION


sessionFromLobby : Lobby.Model -> HostTable.Session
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


displayName : Settings -> String
displayName settings =
    Conn.trimDisplayName settings.oname


pushLog : String -> List String -> List String
pushLog line log =
    List.take 30 (line :: log)


guestStay : GuestTable.Model -> Cmd GuestTable.Msg -> GuestOut msg
guestStay model cmd =
    GuestStay model cmd Cmd.none



-- BEGIN / REMATCH / LEAVE


beginFromLobby : HostTable.Config -> Lobby.Model -> Settings -> Result String ( HostTable.Model, Cmd HostTable.Msg )
beginFromLobby cfg lobby settings =
    if Conn.role lobby.connection /= Just Host || not (Conn.isInMatch lobby.connection) then
        Err ""

    else
        let
            peers =
                Conn.peers lobby.connection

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
                session =
                    let
                        s0 =
                            sessionFromLobby lobby
                    in
                    { s0 | onlineStatus = "" }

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
                        session
                        bindings
                        lobby.host.cpuFill
            in
            Ok (HostTable.effectsToCmd cfg host0 effects)


rematchHost : HostTable.Config -> Settings -> Int -> HostTable.Model -> ( HostTable.Model, Cmd HostTable.Msg )
rematchHost cfg settings seed host0 =
    let
        present =
            Conn.peers host0.connection |> List.map .peer

        plans =
            Host.rematchPlans
                (List.map .name (Match.seats host0.match))
                host0.bindings
                (Match.seats host0.match)
                present

        bindings =
            Host.bindingsFromPlans plans

        session =
            HostTable.sessionOf host0

        ( host1, effects ) =
            HostTable.rematch cfg
                { plans = plans
                , seed = seed
                , minSeconds = settings.min
                , scheduleId = host0.scheduleId
                , fxGen = host0.fxGen
                }
                session
                bindings
                host0.cpuFill
                host0
    in
    HostTable.effectsToCmd cfg host1 effects


leaveCmds : Conn.Connection -> Cmd HostTable.Msg
leaveCmds connection =
    case Conn.role connection of
        Just Host ->
            Cmd.batch
                [ Ports.peerCmd Host.encodeClosedSt
                , Task.succeed () |> Task.perform (\_ -> HostTable.PeerLeaveAfterClosed)
                ]

        Just Guest ->
            Ports.peerCmd Conn.encodeLeave

        Nothing ->
            Cmd.none


restoreLobby : Settings -> Int -> Lobby.Model
restoreLobby settings seed =
    Lobby.init { oname = settings.oname, seed = seed }


guestClosedLobby : Settings -> Int -> GuestTable.Model -> String -> Lobby.Model
guestClosedLobby settings seed guestModel status =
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



-- HEARTBEAT


hostHeartbeat : HostTable.Config -> Float -> HostTable.Model -> Maybe ( HostTable.Model, Cmd HostTable.Msg )
hostHeartbeat cfg nowMs host0 =
    if Conn.role host0.connection /= Just Host then
        Nothing

    else if host0.lastSent == 0 || nowMs - host0.lastSent > 900 then
        Just (HostTable.effectsToCmd cfg host0 [ HostTable.Broadcast ])

    else
        Nothing



-- HOST PEER


handleHostPeer : HostTable.Config -> Settings -> Decode.Value -> HostTable.Model -> HostOut
handleHostPeer cfg settings value host0 =
    case Decode.decodeValue (Decode.field "t" Decode.string) value of
        Ok "act" ->
            case Decode.decodeValue Host.decodeActMsg value of
                Ok msg ->
                    let
                        ( h1, cmd ) =
                            handleHostAct cfg msg.peer msg.action host0
                    in
                    HostStay h1 cmd

                Err _ ->
                    HostStay host0 Cmd.none

        Ok "peers" ->
            handleHostPeersWire cfg value host0

        Ok "st" ->
            HostStay host0 Cmd.none

        _ ->
            case Decode.decodeValue Conn.decodePeerEvent value of
                Err _ ->
                    HostStay host0 Cmd.none

                Ok event ->
                    case event of
                        JoinFailed err ->
                            handleHostJoinFailed settings err host0

                        Joined peerId ->
                            case Conn.step (Joined peerId) host0.connection of
                                Just lobbyConn ->
                                    HostStay
                                        (HostTable.withSession
                                            { connection = lobbyConn
                                            , onlineCode = host0.onlineCode
                                            , onlineStatus = ""
                                            , hostRetries = 0
                                            , remoteHostId = host0.remoteHostId
                                            , hostGoneArmed = host0.hostGoneArmed
                                            , hostGoneCheck = host0.hostGoneCheck
                                            }
                                            host0
                                        )
                                        (Task.perform (\p -> HostTable.PublishPresence (toFloat (Time.posixToMillis p))) Time.now)

                                Nothing ->
                                    HostStay host0 Cmd.none

                        PeersChanged list ->
                            case Conn.step (PeersChanged list) host0.connection of
                                Just next ->
                                    HostStay
                                        (HostTable.withSession
                                            (let
                                                s =
                                                    HostTable.sessionOf host0
                                             in
                                             { s | connection = next }
                                            )
                                            host0
                                        )
                                        Cmd.none

                                Nothing ->
                                    HostStay host0 Cmd.none

                        Leave ->
                            case
                                Conn.step Leave host0.connection
                                    |> Maybe.andThen (Conn.step Reset)
                            of
                                Just idleConn ->
                                    HostStay
                                        (HostTable.withSession
                                            { connection = idleConn
                                            , onlineCode = host0.onlineCode
                                            , onlineStatus = ""
                                            , hostRetries = 0
                                            , remoteHostId = host0.remoteHostId
                                            , hostGoneArmed = host0.hostGoneArmed
                                            , hostGoneCheck = host0.hostGoneCheck
                                            }
                                            host0
                                        )
                                        Cmd.none

                                Nothing ->
                                    HostStay host0 Cmd.none

                        _ ->
                            HostStay host0 Cmd.none


handleHostPeersWire : HostTable.Config -> Decode.Value -> HostTable.Model -> HostOut
handleHostPeersWire cfg value host0 =
    case Decode.decodeValue Host.decodePeersDelta value of
        Err _ ->
            case Decode.decodeValue Conn.decodePeerEvent value of
                Ok (PeersChanged list) ->
                    case Conn.step (PeersChanged list) host0.connection of
                        Just next ->
                            HostStay
                                (HostTable.withSession
                                    (let
                                        s =
                                            HostTable.sessionOf host0
                                     in
                                     { s | connection = next }
                                    )
                                    host0
                                )
                                Cmd.none

                        Nothing ->
                            HostStay host0 Cmd.none

                _ ->
                    HostStay host0 Cmd.none

        Ok delta ->
            case Conn.step (PeersChanged delta.peers) host0.connection of
                Nothing ->
                    HostStay host0 Cmd.none

                Just conn1 ->
                    let
                        host1 =
                            HostTable.withSession
                                (let
                                    s =
                                        HostTable.sessionOf host0
                                 in
                                 { s | connection = conn1 }
                                )
                                host0
                    in
                    if Conn.isInMatch conn1 then
                        let
                            ( h2, cmd ) =
                                applyHostPresence cfg delta.left delta.rejoining host1
                        in
                        HostStay h2 cmd

                    else
                        HostStay host1 Cmd.none


handleHostAct : HostTable.Config -> String -> Protocol.Action -> HostTable.Model -> ( HostTable.Model, Cmd HostTable.Msg )
handleHostAct cfg peer action host0 =
    case Host.seatForPeer peer host0.bindings host0.match of
        Nothing ->
            ( host0, Cmd.none )

        Just seat ->
            let
                intent =
                    Host.interpretAct action
                        { seat = seat
                        , waiting = Match.isWaiting host0.match
                        , next = Match.nextSeat host0.match
                        , waitSeq = host0.waitSeq
                        , promptSeat = Session.promptSeat host0.match
                        }
            in
            case intent of
                Host.Ignore ->
                    ( host0, Cmd.none )

                Host.DoTap ->
                    if host0.paused || host0.menuOpen || Match.isOver host0.match then
                        ( host0, Cmd.none )

                    else
                        HostTable.update HostTable.HumanTap cfg host0

                Host.DoAnswer ans ->
                    HostTable.update (HostTable.Answer ans) cfg host0

                Host.DoPause ->
                    if host0.paused || Match.isOver host0.match || host0.menuOpen then
                        ( host0, Cmd.none )

                    else
                        HostTable.update (HostTable.PauseMenu { pauseSeat = seat }) cfg host0

                Host.DoResume ->
                    if host0.paused && host0.pauseSeat == seat then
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
                            Session.seatName host0.match seat

                        logged =
                            { host0
                                | bindings = bindings1
                                , log =
                                    pushLog
                                        (if on then
                                            nm ++ ": autoplay attivo."

                                         else
                                            nm ++ ": autoplay spento."
                                        )
                                        host0.log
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


applyHostPresence : HostTable.Config -> List String -> List { peer : String, name : String, sameTab : Bool } -> HostTable.Model -> ( HostTable.Model, Cmd HostTable.Msg )
applyHostPresence cfg left rejoining host0 =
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
                            , logs = pushLog out.log acc.logs
                            , needResolve = acc.needResolve || out.resolvePrompt
                            , needClear = acc.needClear || out.clearWait
                            }
                )
                { bindings = host0.bindings
                , match = host0.match
                , logs = host0.log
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
                                    Session.seatName out.match out.seat
                            in
                            ( out.bindings, out.match, pushLog (nm ++ " è tornato al tavolo.") logs )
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

        host1 =
            { host0 | bindings = b2, match = m2, log = logs2 }

        reschedule =
            afterLeft.needResolve || afterLeft.needClear
    in
    if b2 /= host0.bindings || m4 /= host0.match then
        let
            ( host2, effects ) =
                HostTable.step (HostTable.Commit m4 reschedule) cfg host1
        in
        HostTable.effectsToCmd cfg host2 effects

    else
        ( host1, Cmd.none )


handleHostJoinFailed : Settings -> String -> HostTable.Model -> HostOut
handleHostJoinFailed settings err host0 =
    case ( Conn.role host0.connection, err ) of
        ( Just Host, "taken" ) ->
            if host0.hostRetries < 3 then
                let
                    ( code, seed1 ) =
                        randomCode host0.seed

                    name =
                        displayName settings

                    next =
                        HostTable.withSession
                            { connection =
                                Conn.step (StartJoin Host code name) Conn.idle
                                    |> Maybe.withDefault host0.connection
                            , onlineCode = code
                            , onlineStatus = "Mi collego al tavolo…"
                            , hostRetries = host0.hostRetries + 1
                            , remoteHostId = host0.remoteHostId
                            , hostGoneArmed = host0.hostGoneArmed
                            , hostGoneCheck = host0.hostGoneCheck
                            }
                            { host0 | seed = seed1 }
                in
                HostStay next (Ports.peerCmd (Conn.encodeJoin Host code name))

            else
                HostStay
                    (HostTable.withSession
                        { connection = Conn.idle
                        , onlineCode = host0.onlineCode
                        , onlineStatus = "Non riesco a creare il tavolo, riprova tra poco."
                        , hostRetries = 0
                        , remoteHostId = host0.remoteHostId
                        , hostGoneArmed = host0.hostGoneArmed
                        , hostGoneCheck = host0.hostGoneCheck
                        }
                        host0
                    )
                    Cmd.none

        _ ->
            HostStay
                (HostTable.withSession
                    { connection = Conn.idle
                    , onlineCode = host0.onlineCode
                    , onlineStatus = joinFailStatus err
                    , hostRetries = 0
                    , remoteHostId = host0.remoteHostId
                    , hostGoneArmed = host0.hostGoneArmed
                    , hostGoneCheck = host0.hostGoneCheck
                    }
                    host0
                )
                Cmd.none



-- GUEST PEER


handleGuestPeer : GuestTable.Config -> Settings -> Int -> (Int -> msg) -> Decode.Value -> GuestTable.Model -> GuestOut msg
handleGuestPeer cfg settings seed hostGoneMsg value guest0 =
    case Decode.decodeValue (Decode.field "t" Decode.string) value of
        Ok "st" ->
            handleGuestSt cfg settings seed value guest0

        Ok "peers" ->
            handleGuestPeersWire settings seed hostGoneMsg value guest0

        Ok "act" ->
            guestStay guest0 Cmd.none

        _ ->
            case Decode.decodeValue Conn.decodePeerEvent value of
                Err _ ->
                    guestStay guest0 Cmd.none

                Ok event ->
                    case event of
                        JoinFailed err ->
                            GuestToLobby
                                (let
                                    l =
                                        guestClosedLobby settings seed guest0 (joinFailStatus err)
                                 in
                                 { l | connection = Conn.idle, hostRetries = 0 }
                                )

                        Joined peerId ->
                            case Conn.step (Joined peerId) guest0.connection of
                                Just lobbyConn ->
                                    guestStay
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
                                    guestStay guest0 Cmd.none

                        PeersChanged list ->
                            case Conn.step (PeersChanged list) guest0.connection of
                                Just next ->
                                    syncGuestWatch hostGoneMsg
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
                                    guestStay guest0 Cmd.none

                        Leave ->
                            case
                                Conn.step Leave guest0.connection
                                    |> Maybe.andThen (Conn.step Reset)
                            of
                                Just idleConn ->
                                    guestStay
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
                                    guestStay guest0 Cmd.none

                        HostDeparted ->
                            GuestToLobby (guestClosedLobby settings seed guest0 "Il banco ha lasciato la partita.")

                        SnapshotClosed ->
                            GuestToLobby (guestClosedLobby settings seed guest0 "Tavolo chiuso.")

                        _ ->
                            guestStay guest0 Cmd.none


handleGuestSt : GuestTable.Config -> Settings -> Int -> Decode.Value -> GuestTable.Model -> GuestOut msg
handleGuestSt cfg settings seed value guest0 =
    case Decode.decodeValue Guest.decodeStMsg value of
        Err _ ->
            guestStay guest0 Cmd.none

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
                guestStay guest0 Cmd.none

            else
                case GuestTable.apply msg.snap cfg guest0 of
                    GuestTable.Closed ->
                        GuestToLobby (guestClosedLobby settings seed guest0 "Tavolo chiuso.")

                    GuestTable.Ignored ->
                        guestStay guest0 Cmd.none

                    GuestTable.Invalid ->
                        guestStay guest0 Cmd.none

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
                        guestStay guest2 (GuestTable.effectsToCmd effects)


handleGuestPeersWire : Settings -> Int -> (Int -> msg) -> Decode.Value -> GuestTable.Model -> GuestOut msg
handleGuestPeersWire _ _ hostGoneMsg value guest0 =
    case Decode.decodeValue Host.decodePeersDelta value of
        Err _ ->
            case Decode.decodeValue Conn.decodePeerEvent value of
                Ok (PeersChanged list) ->
                    case Conn.step (PeersChanged list) guest0.connection of
                        Just next ->
                            syncGuestWatch hostGoneMsg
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
                            guestStay guest0 Cmd.none

                _ ->
                    guestStay guest0 Cmd.none

        Ok delta ->
            case Conn.step (PeersChanged delta.peers) guest0.connection of
                Nothing ->
                    guestStay guest0 Cmd.none

                Just conn1 ->
                    syncGuestWatch hostGoneMsg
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


syncGuestWatch : (Int -> msg) -> GuestTable.Model -> List Conn.PeerInfo -> GuestOut msg
syncGuestWatch hostGoneMsg guest0 peers =
    if Conn.role guest0.connection /= Just Guest then
        guestStay guest0 Cmd.none

    else if Conn.hostPresent peers then
        let
            hid =
                peers
                    |> List.filter (\p -> p.role == Just "host" && not p.sameTab)
                    |> List.head
                    |> Maybe.map .peer
        in
        guestStay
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
        GuestStay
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
        guestStay guest0 Cmd.none


checkGuestHostGone : Settings -> Int -> Int -> GuestTable.Model -> GuestOut msg
checkGuestHostGone settings seed token guest0 =
    if token /= guest0.hostGoneCheck || not guest0.hostGoneArmed then
        guestStay guest0 Cmd.none

    else if Conn.hostPresent (Conn.peers guest0.connection) then
        guestStay { guest0 | hostGoneArmed = False } Cmd.none

    else
        GuestToLobby
            (guestClosedLobby settings
                seed
                { guest0
                    | hostGoneArmed = False
                    , remoteHostId = Nothing
                }
                "Il banco ha lasciato la partita."
            )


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
