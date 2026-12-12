module Online.Connection exposing
    ( Connection
    , Event(..)
    , PeerInfo
    , Role(..)
    , code
    , decodePeerEvent
    , encodeJoin
    , encodeLeave
    , encodePresence
    , hostPeer
    , hostPresent
    , idle
    , isHostGone
    , isIdle
    , isInMatch
    , isJoining
    , isLeft
    , isLobby
    , me
    , peers
    , role
    , step
    , tag
    , trimDisplayName
    )

{-| Serial online Table Connection lifecycle via phantom State tags.
Idle → Joining → Lobby → InMatch → Left | HostGone.
-}

import Json.Decode as Decode exposing (Decoder)
import Json.Encode as Encode
import StateMachine exposing (Allowed, State(..), map, untag)



-- TYPES


type Role
    = Host
    | Guest


type alias PeerInfo =
    { peer : String
    , name : String
    , role : Maybe String
    , sameTab : Bool
    , t : Float
    }


type alias JoinData =
    { role : Role
    , code : String
    , name : String
    }


type alias TableData =
    { role : Role
    , code : String
    , name : String
    , me : Maybe String
    , peers : List PeerInfo
    , hostPeer : Maybe String
    }


type Connection
    = Idle (State { joining : Allowed } {})
    | Joining (State { lobby : Allowed, idle : Allowed } JoinData)
    | Lobby (State { inMatch : Allowed, left : Allowed, hostGone : Allowed } TableData)
    | InMatch (State { left : Allowed, hostGone : Allowed } TableData)
    | Left (State { idle : Allowed } {})
    | HostGone (State { idle : Allowed } {})


type Event
    = StartJoin Role String String
    | Joined String
    | JoinFailed String
    | PeersChanged (List PeerInfo)
    | MatchStarted
    | Leave
    | HostDeparted
    | Reset
    | SnapshotClosed
    | Ignored



-- CONSTRUCT


idle : Connection
idle =
    Idle (State {})



-- STEP


step : Event -> Connection -> Maybe Connection
step event conn =
    case ( conn, event ) of
        ( Idle _, StartJoin r c n ) ->
            Just (Joining (State { role = r, code = c, name = n }))

        ( Joining (State data), Joined peerId ) ->
            Just
                (Lobby
                    (State
                        { role = data.role
                        , code = data.code
                        , name = data.name
                        , me = Just peerId
                        , peers = []
                        , hostPeer =
                            if data.role == Host then
                                Just peerId

                            else
                                Nothing
                        }
                    )
                )

        ( Joining _, JoinFailed _ ) ->
            Just idle

        ( Lobby s, PeersChanged list ) ->
            Just (Lobby (map (applyPeers list) s))

        ( InMatch s, PeersChanged list ) ->
            Just (InMatch (map (applyPeers list) s))

        ( Lobby s, MatchStarted ) ->
            Just (InMatch (State (untag s)))

        ( Lobby _, Leave ) ->
            Just (Left (State {}))

        ( InMatch _, Leave ) ->
            Just (Left (State {}))

        ( Lobby _, HostDeparted ) ->
            Just (HostGone (State {}))

        ( InMatch _, HostDeparted ) ->
            Just (HostGone (State {}))

        ( Lobby _, SnapshotClosed ) ->
            Just (HostGone (State {}))

        ( InMatch _, SnapshotClosed ) ->
            Just (HostGone (State {}))

        ( Left _, Reset ) ->
            Just idle

        ( HostGone _, Reset ) ->
            Just idle

        ( Lobby s, Joined peerId ) ->
            Just (Lobby (map (\d -> { d | me = Just peerId }) s))

        ( _, Ignored ) ->
            Just conn

        _ ->
            Nothing


applyPeers : List PeerInfo -> TableData -> TableData
applyPeers list data =
    let
        nextMe =
            list
                |> List.filter .sameTab
                |> List.head
                |> Maybe.map .peer
                |> (\m ->
                        case m of
                            Just id ->
                                Just id

                            Nothing ->
                                data.me
                   )

        nextHost =
            case data.role of
                Host ->
                    nextMe

                Guest ->
                    list
                        |> List.filter
                            (\p ->
                                p.role
                                    == Just "host"
                                    && not p.sameTab
                            )
                        |> List.head
                        |> Maybe.map .peer
                        |> (\h ->
                                case h of
                                    Just id ->
                                        Just id

                                    Nothing ->
                                        data.hostPeer
                           )
    in
    { data | peers = list, me = nextMe, hostPeer = nextHost }



-- QUERIES


isIdle : Connection -> Bool
isIdle conn =
    case conn of
        Idle _ ->
            True

        _ ->
            False


isJoining : Connection -> Bool
isJoining conn =
    case conn of
        Joining _ ->
            True

        _ ->
            False


isLobby : Connection -> Bool
isLobby conn =
    case conn of
        Lobby _ ->
            True

        _ ->
            False


isInMatch : Connection -> Bool
isInMatch conn =
    case conn of
        InMatch _ ->
            True

        _ ->
            False


isLeft : Connection -> Bool
isLeft conn =
    case conn of
        Left _ ->
            True

        _ ->
            False


isHostGone : Connection -> Bool
isHostGone conn =
    case conn of
        HostGone _ ->
            True

        _ ->
            False


code : Connection -> Maybe String
code conn =
    case conn of
        Joining s ->
            Just (untag s).code

        Lobby s ->
            Just (untag s).code

        InMatch s ->
            Just (untag s).code

        _ ->
            Nothing


role : Connection -> Maybe Role
role conn =
    case conn of
        Joining s ->
            Just (untag s).role

        Lobby s ->
            Just (untag s).role

        InMatch s ->
            Just (untag s).role

        _ ->
            Nothing


peers : Connection -> List PeerInfo
peers conn =
    case conn of
        Lobby s ->
            (untag s).peers

        InMatch s ->
            (untag s).peers

        _ ->
            []


me : Connection -> Maybe String
me conn =
    case conn of
        Lobby s ->
            (untag s).me

        InMatch s ->
            (untag s).me

        _ ->
            Nothing


hostPeer : Connection -> Maybe String
hostPeer conn =
    case conn of
        Lobby s ->
            (untag s).hostPeer

        InMatch s ->
            (untag s).hostPeer

        _ ->
            Nothing


{-| Remote host visible in a peer list (`role == host`, not same tab).
-}
hostPresent : List PeerInfo -> Bool
hostPresent list =
    List.any
        (\p ->
            p.role
                == Just "host"
                && not p.sameTab
        )
        list


{-| Display name sanitize for join/presence encode (trim, empty→Giocatore, max 12).
-}
trimDisplayName : String -> String
trimDisplayName raw =
    let
        n =
            String.trim raw
    in
    if n == "" then
        "Giocatore"

    else
        String.left 12 n


tag : Connection -> String
tag conn =
    case conn of
        Idle _ ->
            "idle"

        Joining _ ->
            "joining"

        Lobby _ ->
            "lobby"

        InMatch _ ->
            "inMatch"

        Left _ ->
            "left"

        HostGone _ ->
            "hostGone"



-- PORT JSON


encodeJoin : Role -> String -> String -> Encode.Value
encodeJoin r c name =
    Encode.object
        [ ( "op", Encode.string "join" )
        , ( "code", Encode.string (String.toLower c) )
        , ( "host"
          , Encode.bool
                (case r of
                    Host ->
                        True

                    Guest ->
                        False
                )
          )
        , ( "name", Encode.string (trimDisplayName name) )
        ]


encodeLeave : Encode.Value
encodeLeave =
    Encode.object [ ( "op", Encode.string "leave" ) ]


encodePresence : String -> Role -> Float -> Encode.Value
encodePresence name r t =
    Encode.object
        [ ( "op", Encode.string "presence" )
        , ( "presence"
          , Encode.object
                [ ( "name", Encode.string (trimDisplayName name) )
                , ( "role"
                  , Encode.string
                        (case r of
                            Host ->
                                "host"

                            Guest ->
                                "guest"
                        )
                  )
                , ( "t", Encode.float t )
                ]
          )
        ]


decodePeerInfo : Decoder PeerInfo
decodePeerInfo =
    Decode.map5 PeerInfo
        (Decode.field "peer" Decode.string)
        (Decode.oneOf
            [ Decode.at [ "presence", "name" ] Decode.string
            , Decode.succeed ""
            ]
        )
        (Decode.maybe (Decode.at [ "presence", "role" ] Decode.string))
        (Decode.oneOf [ Decode.field "sameTab" Decode.bool, Decode.succeed False ])
        (Decode.oneOf
            [ Decode.at [ "presence", "t" ] Decode.float
            , Decode.succeed 0
            ]
        )


decodePeerEvent : Decoder Event
decodePeerEvent =
    Decode.field "t" Decode.string
        |> Decode.andThen
            (\t ->
                case t of
                    "joined" ->
                        Decode.map Joined (Decode.field "peer" Decode.string)

                    "error" ->
                        Decode.map JoinFailed (Decode.field "code" Decode.string)

                    "peers" ->
                        Decode.map PeersChanged (Decode.field "peers" (Decode.list decodePeerInfo))

                    "host-gone" ->
                        Decode.succeed HostDeparted

                    "left" ->
                        Decode.succeed Leave

                    "st" ->
                        Decode.oneOf
                            [ Decode.at [ "data", "closed" ] Decode.bool
                                |> Decode.andThen
                                    (\c ->
                                        if c then
                                            Decode.succeed SnapshotClosed

                                        else
                                            Decode.succeed Ignored
                                    )
                            , Decode.at [ "data", "closed" ] Decode.int
                                |> Decode.andThen
                                    (\n ->
                                        if n /= 0 then
                                            Decode.succeed SnapshotClosed

                                        else
                                            Decode.succeed Ignored
                                    )
                            , Decode.succeed Ignored
                            ]

                    "act" ->
                        Decode.succeed Ignored

                    _ ->
                        Decode.succeed Ignored
            )
