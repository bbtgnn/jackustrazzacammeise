module App.GuestLink exposing
    ( Outcome
    , checkHostGone
    , handlePeer
    )

{-| Guest online I/O: wire decode + presence PeerOut; st/peer/host-gone Commit live in `Page.Table.Guest`.
Route crosses `Outcome` only for the guest role. Peer policy lives in `Online.Presence`.
-}

import Json.Decode as Decode
import Online.Connection as Conn exposing (Event(..))
import Online.GuestMirror as Guest
import Online.HostRules as Host
import Online.Presence as OnlinePresence
import Page.Table.Guest as GuestTable
import Settings exposing (Settings)



-- OUTCOME (re-export Guest TEA)


type alias Outcome msg =
    GuestTable.Outcome msg



-- PEER


handlePeer : GuestTable.Config -> Settings -> Int -> (Int -> msg) -> Decode.Value -> GuestTable.Model -> Outcome msg
handlePeer cfg settings seed hostGoneMsg value guest0 =
    case Decode.decodeValue (Decode.field "t" Decode.string) value of
        Ok "st" ->
            handleSt cfg settings seed value guest0

        Ok "peers" ->
            handlePeersWire settings seed hostGoneMsg value guest0

        Ok "act" ->
            GuestTable.Stay guest0 Cmd.none Cmd.none

        _ ->
            case Decode.decodeValue Conn.decodePeerEvent value of
                Err _ ->
                    GuestTable.Stay guest0 Cmd.none Cmd.none

                Ok event ->
                    GuestTable.applyPeer settings
                        seed
                        guest0
                        (OnlinePresence.handleGuestPeer
                            (peerCtx settings seed hostGoneMsg)
                            (OnlinePresence.WireEvent event)
                            guest0.presence
                        )


handleSt : GuestTable.Config -> Settings -> Int -> Decode.Value -> GuestTable.Model -> Outcome msg
handleSt cfg settings seed value guest0 =
    case Decode.decodeValue Guest.decodeStMsg value of
        Err _ ->
            GuestTable.Stay guest0 Cmd.none Cmd.none

        Ok msg ->
            GuestTable.applySt cfg settings seed msg guest0


handlePeersWire : Settings -> Int -> (Int -> msg) -> Decode.Value -> GuestTable.Model -> Outcome msg
handlePeersWire settings seed hostGoneMsg value guest0 =
    case Decode.decodeValue Host.decodePeersDelta value of
        Err _ ->
            case Decode.decodeValue Conn.decodePeerEvent value of
                Ok (PeersChanged list) ->
                    GuestTable.applyPeer settings
                        seed
                        guest0
                        (OnlinePresence.handleGuestPeer
                            (peerCtx settings seed hostGoneMsg)
                            (OnlinePresence.WireEvent (PeersChanged list))
                            guest0.presence
                        )

                _ ->
                    GuestTable.Stay guest0 Cmd.none Cmd.none

        Ok delta ->
            GuestTable.applyPeer settings
                seed
                guest0
                (OnlinePresence.handleGuestPeer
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


checkHostGone : Settings -> Int -> Int -> GuestTable.Model -> Outcome msg
checkHostGone settings seed token guest0 =
    GuestTable.checkHostGone settings seed token guest0
