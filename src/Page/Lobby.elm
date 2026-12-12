module Page.Lobby exposing
    ( Intent(..)
    , Model
    , Msg(..)
    , init
    , subscriptions
    , update
    , view
    )

{-| Online Table before Match: create/join, peers, host-gone. Session travels with this screen.
-}

import Html exposing (Html, button, div, h2, input, li, main_, p, section, span, text)
import Html.Attributes as Attr
import Html.Events as Events
import Json.Decode as Decode
import Online.Connection as Conn exposing (Event(..), Role(..))
import Online.Guest as Guest
import Online.Host as Host
import Online.Presence as OnlinePresence
import Ports
import Task
import Time



-- MODEL


type alias Model =
    { oname : String
    , seed : Int
    , presence : OnlinePresence.Presence
    , host : Host.HostState
    , guest : Guest.GuestState
    }


init : { oname : String, seed : Int } -> Model
init cfg =
    { oname = String.left 12 cfg.oname
    , seed = cfg.seed
    , presence = OnlinePresence.idle
    , host = Host.init
    , guest = Guest.init
    }



-- MSG / INTENT


type Msg
    = NameInput String
    | CodeInput String
    | CreateTable
    | JoinTable
    | LeaveTable
    | IncOnlineCpu
    | DecOnlineCpu
    | StartMatch
    | PeerMsg Decode.Value
    | PublishPresence Float
    | PeerLeaveAfterClosed
    | HostGoneCheck Int


type Intent
    = Stay
    | QuitToSetup
    | StartOnlineMatch



-- UPDATE


update : Msg -> Model -> ( Model, Cmd Msg, Intent )
update msg model =
    case msg of
        NameInput name ->
            ( { model | oname = String.left 12 name }, Cmd.none, Stay )

        CodeInput code ->
            ( mapPresence (\p -> { p | onlineCode = String.left 4 (String.toLower code) }) model
            , Cmd.none
            , Stay
            )

        CreateTable ->
            beginOnline Host model

        JoinTable ->
            let
                code =
                    String.toLower (String.trim model.presence.onlineCode)
            in
            if String.length code /= 4 then
                ( mapPresence
                    (\p ->
                        { p
                            | onlineStatus =
                                "Il codice è di 4 caratteri, lo trovi sul telefono di chi ha creato il tavolo."
                        }
                    )
                    model
                , Cmd.none
                , Stay
                )

            else
                beginOnline Guest (mapPresence (\p -> { p | onlineCode = code }) model)

        LeaveTable ->
            leave model

        IncOnlineCpu ->
            if Conn.role model.presence.connection == Just Host && Conn.isLobby model.presence.connection then
                let
                    h =
                        model.host

                    nPeers =
                        List.length (Conn.peers model.presence.connection)

                    cpu =
                        min (10 - nPeers) (h.cpuFill + 1)
                in
                ( { model | host = { h | cpuFill = max 0 cpu } }, Cmd.none, Stay )

            else
                let
                    h =
                        model.host
                in
                ( { model | host = { h | cpuFill = min 8 (h.cpuFill + 1) } }, Cmd.none, Stay )

        DecOnlineCpu ->
            let
                h =
                    model.host
            in
            ( { model | host = { h | cpuFill = max 0 (h.cpuFill - 1) } }, Cmd.none, Stay )

        StartMatch ->
            if Conn.role model.presence.connection == Just Host && Conn.isLobby model.presence.connection then
                let
                    peers =
                        Conn.peers model.presence.connection

                    n =
                        List.length peers + model.host.cpuFill
                in
                if n < 2 then
                    ( mapPresence (\p -> { p | onlineStatus = "Servono almeno 2 posti al tavolo." }) model
                    , Cmd.none
                    , Stay
                    )

                else
                    case Conn.step MatchStarted model.presence.connection of
                        Just inMatch ->
                            ( mapPresence (\p -> { p | connection = inMatch, onlineStatus = "" }) model
                            , Cmd.none
                            , StartOnlineMatch
                            )

                        Nothing ->
                            ( model, Cmd.none, Stay )

            else
                ( model, Cmd.none, Stay )

        PeerMsg value ->
            handlePeerMsg value model

        PublishPresence t ->
            case Conn.role model.presence.connection of
                Just r ->
                    ( model
                    , Ports.peerCmd (Conn.encodePresence (Conn.trimDisplayName model.oname) r t)
                    , Stay
                    )

                Nothing ->
                    ( model, Cmd.none, Stay )

        PeerLeaveAfterClosed ->
            ( model, Ports.peerCmd Conn.encodeLeave, Stay )

        HostGoneCheck token ->
            case OnlinePresence.checkGone token model.presence of
                OnlinePresence.Ignore ->
                    ( model, Cmd.none, Stay )

                OnlinePresence.Disarm presence1 ->
                    ( { model | presence = presence1 }, Cmd.none, Stay )

                OnlinePresence.Confirmed presence1 ->
                    tableClosed "Il banco ha lasciato la partita." { model | presence = presence1 }



-- ONLINE HELPERS


mapPresence : (OnlinePresence.Presence -> OnlinePresence.Presence) -> Model -> Model
mapPresence f model =
    let
        p =
            model.presence
    in
    { model | presence = f p }


beginOnline : Role -> Model -> ( Model, Cmd Msg, Intent )
beginOnline role model =
    let
        name =
            Conn.trimDisplayName model.oname

        ( code, seed1 ) =
            case role of
                Host ->
                    OnlinePresence.randomCode model.seed

                Guest ->
                    ( model.presence.onlineCode, model.seed )
    in
    case Conn.step (StartJoin role code name) Conn.idle of
        Just joining ->
            let
                hostRetries =
                    case role of
                        Host ->
                            model.presence.hostRetries

                        Guest ->
                            0

                next =
                    { model
                        | seed = seed1
                        , oname = name
                        , host =
                            case role of
                                Host ->
                                    Host.init

                                Guest ->
                                    model.host
                        , guest = Guest.init
                    }
                        |> mapPresence
                            (\p ->
                                { p
                                    | connection = joining
                                    , onlineCode = code
                                    , onlineStatus = "Mi collego al tavolo…"
                                    , hostRetries = hostRetries
                                }
                            )
            in
            ( next
            , Ports.peerCmd (Conn.encodeJoin role code name)
            , Stay
            )

        Nothing ->
            ( mapPresence (\p -> { p | onlineStatus = "Non riesco a collegarmi, riprova." }) model
            , Cmd.none
            , Stay
            )


leave : Model -> ( Model, Cmd Msg, Intent )
leave model =
    let
        afterLeave =
            case Conn.step Leave model.presence.connection of
                Just left ->
                    Conn.step Reset left |> Maybe.withDefault Conn.idle

                Nothing ->
                    Conn.step Reset model.presence.connection |> Maybe.withDefault Conn.idle

        leaveCmd =
            case Conn.role model.presence.connection of
                Just Host ->
                    Cmd.batch
                        [ Ports.peerCmd Host.encodeClosedSt
                        , Task.succeed () |> Task.perform (\_ -> PeerLeaveAfterClosed)
                        ]

                _ ->
                    if Conn.isIdle model.presence.connection then
                        Cmd.none

                    else
                        Ports.peerCmd Conn.encodeLeave
    in
    ( mapPresence
        (\p ->
            { p
                | connection = afterLeave
                , onlineStatus = ""
                , hostRetries = 0
                , remoteHostId = Nothing
                , hostGoneArmed = False
                , hostGoneCheck = p.hostGoneCheck + 1
            }
        )
        { model | host = Host.init, guest = Guest.init }
    , leaveCmd
    , QuitToSetup
    )


handlePeerMsg : Decode.Value -> Model -> ( Model, Cmd Msg, Intent )
handlePeerMsg value model =
    case Decode.decodeValue (Decode.field "t" Decode.string) value of
        Ok "peers" ->
            handlePeersWire value model

        Ok "st" ->
            case Decode.decodeValue Conn.decodePeerEvent value of
                Ok SnapshotClosed ->
                    tableClosed "Tavolo chiuso." model

                _ ->
                    ( model, Cmd.none, Stay )

        Ok "act" ->
            ( model, Cmd.none, Stay )

        _ ->
            case Decode.decodeValue Conn.decodePeerEvent value of
                Err _ ->
                    ( model, Cmd.none, Stay )

                Ok event ->
                    case event of
                        JoinFailed err ->
                            handleJoinFailed err model

                        Joined peerId ->
                            case Conn.step (Joined peerId) model.presence.connection of
                                Just lobby ->
                                    ( mapPresence
                                        (\p -> { p | connection = lobby, onlineStatus = "", hostRetries = 0 })
                                        model
                                    , Task.perform (\p -> PublishPresence (toFloat (Time.posixToMillis p))) Time.now
                                    , Stay
                                    )

                                Nothing ->
                                    ( model, Cmd.none, Stay )

                        PeersChanged list ->
                            case Conn.step (PeersChanged list) model.presence.connection of
                                Just next ->
                                    syncHostWatch (mapPresence (\p -> { p | connection = next }) model) list

                                Nothing ->
                                    ( model, Cmd.none, Stay )

                        Leave ->
                            case
                                Conn.step Leave model.presence.connection
                                    |> Maybe.andThen (Conn.step Reset)
                            of
                                Just idleConn ->
                                    ( mapPresence (\p -> { p | connection = idleConn, onlineStatus = "" })
                                        { model | host = Host.init, guest = Guest.init }
                                    , Cmd.none
                                    , Stay
                                    )

                                Nothing ->
                                    ( model, Cmd.none, Stay )

                        HostDeparted ->
                            tableClosed "Il banco ha lasciato la partita." model

                        SnapshotClosed ->
                            tableClosed "Tavolo chiuso." model

                        _ ->
                            ( model, Cmd.none, Stay )


handlePeersWire : Decode.Value -> Model -> ( Model, Cmd Msg, Intent )
handlePeersWire value model =
    case Decode.decodeValue Host.decodePeersDelta value of
        Err _ ->
            case Decode.decodeValue Conn.decodePeerEvent value of
                Ok (PeersChanged list) ->
                    case Conn.step (PeersChanged list) model.presence.connection of
                        Just next ->
                            syncHostWatch (mapPresence (\p -> { p | connection = next }) model) list

                        Nothing ->
                            ( model, Cmd.none, Stay )

                _ ->
                    ( model, Cmd.none, Stay )

        Ok delta ->
            case Conn.step (PeersChanged delta.peers) model.presence.connection of
                Nothing ->
                    ( model, Cmd.none, Stay )

                Just conn1 ->
                    let
                        h =
                            model.host

                        cpu =
                            max 0 (min h.cpuFill (10 - List.length delta.peers))

                        withCpu =
                            mapPresence (\p -> { p | connection = conn1 })
                                { model | host = { h | cpuFill = cpu } }
                    in
                    syncHostWatch withCpu delta.peers


syncHostWatch : Model -> List Conn.PeerInfo -> ( Model, Cmd Msg, Intent )
syncHostWatch model peers =
    let
        ( presence1, cmd ) =
            OnlinePresence.armGone HostGoneCheck model.presence peers
    in
    ( { model | presence = presence1 }, cmd, Stay )


tableClosed : String -> Model -> ( Model, Cmd Msg, Intent )
tableClosed status model =
    let
        presence1 =
            OnlinePresence.clearWatch (OnlinePresence.stepClosed model.presence)
                |> (\p -> { p | onlineStatus = status })
    in
    ( { model | presence = presence1, guest = Guest.init }
    , Cmd.none
    , Stay
    )


handleJoinFailed : String -> Model -> ( Model, Cmd Msg, Intent )
handleJoinFailed err model =
    case
        OnlinePresence.joinRetry (Conn.role model.presence.connection)
            err
            (Conn.trimDisplayName model.oname)
            model.seed
            model.presence
    of
        OnlinePresence.Retry { presence, seed, code, name } ->
            ( { model | presence = presence, seed = seed }
            , Ports.peerCmd (Conn.encodeJoin Host code name)
            , Stay
            )

        OnlinePresence.Fail presence _ ->
            ( { model | presence = presence }, Cmd.none, Stay )



-- SUBSCRIPTIONS


subscriptions : Model -> Sub Msg
subscriptions _ =
    Sub.none



-- VIEW


view : (Msg -> msg) -> Model -> Html msg
view toMsg model =
    main_ [ Attr.id "lobby", Attr.class "shell", Attr.attribute "aria-label" "Lobby online" ]
        [ section [ Attr.class "panel" ]
            [ viewOnlinePanel toMsg model ]
        ]


viewOnlinePanel : (Msg -> msg) -> Model -> Html msg
viewOnlinePanel toMsg model =
    let
        inLobby =
            Conn.isLobby model.presence.connection || Conn.isJoining model.presence.connection

        lobbyPeers =
            Conn.peers model.presence.connection
                |> List.filter (\p -> String.trim p.name /= "")
                |> List.sortBy
                    (\p ->
                        ( if p.role == Just "host" then
                            0

                          else
                            1
                        , p.t
                        )
                    )

        codeLabel =
            Maybe.withDefault model.presence.onlineCode (Conn.code model.presence.connection)
                |> String.toUpper

        isHost =
            Conn.role model.presence.connection == Just Host
    in
    if Conn.isHostGone model.presence.connection then
        div [ Attr.class "opt", Attr.id "onlinep" ]
            [ h2 [] [ text "Tavolo chiuso" ]
            , p [ Attr.class "warn" ] [ text model.presence.onlineStatus ]
            , button [ Attr.type_ "button", Attr.class "ghost", Events.onClick (toMsg LeaveTable) ] [ text "Torna al setup" ]
            ]

    else if inLobby then
        div [ Attr.class "opt", Attr.id "lobby" ]
            [ h2 []
                [ text "Tavolo "
                , span [ Attr.class "code" ] [ text codeLabel ]
                ]
            , p [ Attr.class "note", Attr.id "lnote" ]
                [ text
                    (if isHost then
                        "Dai questo codice agli amici: lo scrivono in \"Gioca online\" e toccano Entra."

                     else
                        "Sei al tavolo. Aspetta che il banco inizi la partita."
                    )
                ]
            , Html.ul [ Attr.id "lpl", Attr.class "lpl" ]
                (if List.isEmpty lobbyPeers then
                    [ li [] [ text "Collegamento…" ] ]

                 else
                    List.map lobbyPeerRow lobbyPeers
                )
            , p [ Attr.class "warn", Attr.id "lwait" ]
                [ text
                    (if Conn.isJoining model.presence.connection then
                        model.presence.onlineStatus

                     else
                        ""
                    )
                ]
            , if isHost && Conn.isLobby model.presence.connection then
                div [ Attr.id "lhost", Attr.class "opt" ]
                    [ div [ Attr.class "stp" ]
                        [ button
                            [ Attr.type_ "button"
                            , Attr.id "cm"
                            , Attr.attribute "aria-label" "Meno CPU"
                            , Events.onClick (toMsg DecOnlineCpu)
                            ]
                            [ text "−" ]
                        , Html.node "output" [ Attr.id "cn" ] [ text (String.fromInt model.host.cpuFill) ]
                        , button
                            [ Attr.type_ "button"
                            , Attr.id "cp"
                            , Attr.attribute "aria-label" "Più CPU"
                            , Events.onClick (toMsg IncOnlineCpu)
                            ]
                            [ text "+" ]
                        ]
                    , p [ Attr.class "note" ] [ text "CPU di riempimento al tavolo." ]
                    , button
                        [ Attr.type_ "button"
                        , Attr.id "lstart"
                        , Attr.class "big"
                        , Attr.disabled (List.length lobbyPeers + model.host.cpuFill < 2)
                        , Events.onClick (toMsg StartMatch)
                        ]
                        [ text "Si gioca!" ]
                    ]

              else
                text ""
            , button [ Attr.type_ "button", Attr.id "lleave", Attr.class "ghost", Events.onClick (toMsg LeaveTable) ] [ text "Esci dal tavolo" ]
            ]

    else
        div [ Attr.class "opt", Attr.id "onlinep" ]
            [ h2 [] [ text "Gioca online" ]
            , p [ Attr.class "note" ]
                [ text "Ognuno gioca dal suo telefono. Chi crea il tavolo fa da banco: tiene la partita e deve restare con la pagina aperta fino alla fine." ]
            , Html.label [ Attr.class "opt" ]
                [ span [] [ text "Il tuo nome" ]
                , input
                    [ Attr.id "oname"
                    , Attr.class "tx"
                    , Attr.type_ "text"
                    , Attr.maxlength 12
                    , Attr.attribute "autocomplete" "nickname"
                    , Attr.value model.oname
                    , Events.onInput (toMsg << NameInput)
                    ]
                    []
                ]
            , button
                [ Attr.type_ "button"
                , Attr.id "create"
                , Attr.class "big"
                , Events.onClick (toMsg CreateTable)
                ]
                [ text "Crea un tavolo" ]
            , span [ Attr.class "note" ] [ text "Oppure entra al tavolo di un amico:" ]
            , div [ Attr.class "join" ]
                [ input
                    [ Attr.id "ocode"
                    , Attr.class "tx"
                    , Attr.type_ "text"
                    , Attr.maxlength 4
                    , Attr.placeholder "CODICE"
                    , Attr.attribute "aria-label" "Codice del tavolo"
                    , Attr.attribute "autocapitalize" "characters"
                    , Attr.attribute "autocomplete" "off"
                    , Attr.value model.presence.onlineCode
                    , Events.onInput (toMsg << CodeInput)
                    ]
                    []
                , button
                    [ Attr.type_ "button"
                    , Attr.id "join"
                    , Attr.class "big alt"
                    , Events.onClick (toMsg JoinTable)
                    ]
                    [ text "Entra" ]
                ]
            , p [ Attr.class "warn", Attr.id "ostat" ] [ text model.presence.onlineStatus ]
            ]


lobbyPeerRow : Conn.PeerInfo -> Html msg
lobbyPeerRow p =
    li []
        [ text (String.left 12 p.name)
        , if p.role == Just "host" then
            Html.em [] [ text " banco" ]

          else
            text ""
        , if p.sameTab then
            Html.em [ Attr.class "y" ] [ text " tu" ]

          else
            text ""
        ]
