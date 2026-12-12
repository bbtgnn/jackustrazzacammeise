module Page.LobbyTest exposing (tests)

{-| Page.Lobby owns the online session before Match; update returns (Model, Cmd, Intent).
-}

import Expect
import Json.Encode as Encode
import Online.Connection as Conn exposing (Event(..), Role(..))
import Online.GuestMirror as Guest
import Online.HostRules as Host
import Page.Lobby as Lobby exposing (Intent(..), Msg(..))
import Settings
import Test exposing (Test, describe, test)
import Test.Html.Query as Query
import Test.Html.Selector as Selector


seeded : Lobby.Model
seeded =
    Lobby.init { oname = "Giò", seed = 42 }


settings : Settings.Settings
settings =
    let
        s =
            Settings.defaults
    in
    { s | oname = "Giò" }


lobbyUpdate : Lobby.Msg -> Lobby.Model -> ( Lobby.Model, Cmd Lobby.Msg, Lobby.Intent )
lobbyUpdate =
    Lobby.update settings


lobbyPeers : List Conn.PeerInfo
lobbyPeers =
    [ { peer = "host-id", name = "Banco", role = Just "host", sameTab = True, t = 1 }
    , { peer = "guest-id", name = "Ospite", role = Just "guest", sameTab = False, t = 2 }
    ]


{-| Host at Lobby with dirtied seat state — peer Leave should reset via ResetLobbySeats.
-}
hostLobbyDirtySeats : Lobby.Model
hostLobbyDirtySeats =
    let
        conn =
            Conn.idle
                |> Conn.step (StartJoin Host "ab12" "Giò")
                |> Maybe.andThen (Conn.step (Joined "host-id"))
                |> Maybe.andThen (Conn.step (PeersChanged lobbyPeers))
                |> Maybe.withDefault Conn.idle

        p =
            seeded.presence

        h =
            seeded.host

        g =
            Guest.init
    in
    { seeded
        | presence = { p | connection = conn, onlineCode = "ab12" }
        , host = { h | cpuFill = 3, episode = "dirty" }
        , guest = { g | ep = "dirty", seq = 9 }
    }


withCode : String -> Lobby.Model -> Lobby.Model
withCode code model =
    let
        p =
            model.presence
    in
    { model | presence = { p | onlineCode = code } }


tests : Test
tests =
    describe "Page.Lobby TEA"
        [ test "init carries oname and idle connection" <|
            \_ ->
                Expect.all
                    [ \_ -> Expect.equal "Giò" seeded.oname
                    , \_ -> Expect.equal True (Conn.isIdle seeded.presence.connection)
                    , \_ -> Expect.equal "" seeded.presence.onlineCode
                    ]
                    ()
        , test "CodeInput lowercases and truncates to 4; Stay" <|
            \_ ->
                let
                    ( after, _, intent ) =
                        lobbyUpdate (CodeInput "AbCdEf") seeded
                in
                Expect.all
                    [ \_ -> Expect.equal Stay intent
                    , \_ -> Expect.equal "abcd" after.presence.onlineCode
                    ]
                    ()
        , test "NameInput truncates to 12; PersistStay" <|
            \_ ->
                let
                    ( after, _, intent ) =
                        lobbyUpdate (NameInput "1234567890ABCDE") seeded
                in
                Expect.all
                    [ \_ -> Expect.equal PersistStay intent
                    , \_ -> Expect.equal "1234567890AB" after.oname
                    ]
                    ()
        , test "CreateTable starts Host joining and PersistStay" <|
            \_ ->
                let
                    ( after, _, intent ) =
                        lobbyUpdate CreateTable seeded
                in
                Expect.all
                    [ \_ -> Expect.equal PersistStay intent
                    , \_ -> Expect.equal (Just Host) (Conn.role after.presence.connection)
                    , \_ -> Expect.equal True (Conn.isJoining after.presence.connection)
                    , \_ -> Expect.equal 4 (String.length after.presence.onlineCode)
                    ]
                    ()
        , test "JoinTable with short code sets status and Stay" <|
            \_ ->
                let
                    ( after, _, intent ) =
                        lobbyUpdate JoinTable (withCode "ab" seeded)
                in
                Expect.all
                    [ \_ -> Expect.equal Stay intent
                    , \_ -> Expect.equal True (Conn.isIdle after.presence.connection)
                    , \_ ->
                        Expect.equal
                            "Il codice è di 4 caratteri, lo trovi sul telefono di chi ha creato il tavolo."
                            after.presence.onlineStatus
                    ]
                    ()
        , test "JoinTable with 4-char code starts Guest joining; PersistStay" <|
            \_ ->
                let
                    ( after, _, intent ) =
                        lobbyUpdate JoinTable (withCode "wxyz" seeded)
                in
                Expect.all
                    [ \_ -> Expect.equal PersistStay intent
                    , \_ -> Expect.equal (Just Guest) (Conn.role after.presence.connection)
                    , \_ -> Expect.equal True (Conn.isJoining after.presence.connection)
                    , \_ -> Expect.equal "wxyz" after.presence.onlineCode
                    ]
                    ()
        , test "LeaveTable from idle returns QuitToSetup" <|
            \_ ->
                let
                    ( _, _, intent ) =
                        lobbyUpdate LeaveTable seeded
                in
                Expect.equal QuitToSetup intent
        , test "peer Leave resets host/guest seats to Host.init/Guest.init" <|
            \_ ->
                let
                    leaveWire =
                        Encode.object [ ( "t", Encode.string "left" ) ]

                    ( after, _, intent ) =
                        lobbyUpdate (PeerMsg leaveWire) hostLobbyDirtySeats
                in
                Expect.all
                    [ \_ -> Expect.equal Stay intent
                    , \_ -> Expect.equal Host.init after.host
                    , \_ -> Expect.equal Guest.init after.guest
                    , \_ -> Expect.equal True (Conn.isIdle after.presence.connection)
                    ]
                    ()
        , test "StartMatch when not ready stays" <|
            \_ ->
                let
                    ( after, _, intent ) =
                        lobbyUpdate StartMatch seeded
                in
                Expect.all
                    [ \_ -> Expect.equal Stay intent
                    , \_ -> Expect.equal seeded after
                    ]
                    ()
        , test "IncOnlineCpu / DecOnlineCpu adjust host.cpuFill" <|
            \_ ->
                let
                    ( up, _, i1 ) =
                        lobbyUpdate IncOnlineCpu seeded

                    ( down, _, i2 ) =
                        lobbyUpdate DecOnlineCpu up
                in
                Expect.all
                    [ \_ -> Expect.equal Stay i1
                    , \_ -> Expect.equal Stay i2
                    , \_ -> Expect.equal 1 up.host.cpuFill
                    , \_ -> Expect.equal 0 down.host.cpuFill
                    ]
                    ()
        , test "view shows create/join chrome when idle" <|
            \_ ->
                Lobby.view identity seeded
                    |> Query.fromHtml
                    |> Query.has [ Selector.id "create", Selector.text "Crea un tavolo" ]
        ]
