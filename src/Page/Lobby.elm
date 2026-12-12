module Page.Lobby exposing
    ( Intent(..)
    , Model
    , Msg(..)
    , init
    , subscriptions
    , toPlayBag
    , update
    , view
    )

{-| Online Table before Match: create/join, peers, host-gone. Session travels with this screen.
-}

import Html exposing (Html, button, div, h2, input, li, main_, p, section, span, text)
import Html as Html
import Html.Attributes as Attr
import Html.Events as Events
import Json.Decode as Decode
import Online.Connection as Conn exposing (Connection, Event(..), Role(..))
import Online.Guest as Guest
import Online.Host as Host
import Ports
import Process
import Task
import Time



-- MODEL


type alias Model =
    { oname : String
    , seed : Int
    , onlineCode : String
    , onlineStatus : String
    , connection : Connection
    , hostRetries : Int
    , host : Host.HostState
    , guest : Guest.GuestState
    , remoteHostId : Maybe String
    , hostGoneArmed : Bool
    , hostGoneCheck : Int
    }


init : { oname : String, seed : Int } -> Model
init cfg =
    { oname = String.left 12 cfg.oname
    , seed = cfg.seed
    , onlineCode = ""
    , onlineStatus = ""
    , connection = Conn.idle
    , hostRetries = 0
    , host = Host.init
    , guest = Guest.init
    , remoteHostId = Nothing
    , hostGoneArmed = False
    , hostGoneCheck = 0
    }


{-| Pack session into a transitional Table PlayBag shell (caller fills play chrome).
-}
toPlayBag : Model -> { connection : Connection, onlineCode : String, onlineStatus : String, hostRetries : Int, host : Host.HostState, guest : Guest.GuestState, remoteHostId : Maybe String, hostGoneArmed : Bool, hostGoneCheck : Int }
toPlayBag m =
    { connection = m.connection
    , onlineCode = m.onlineCode
    , onlineStatus = m.onlineStatus
    , hostRetries = m.hostRetries
    , host = m.host
    , guest = m.guest
    , remoteHostId = m.remoteHostId
    , hostGoneArmed = m.hostGoneArmed
    , hostGoneCheck = m.hostGoneCheck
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
            ( { model | onlineCode = String.left 4 (String.toLower code) }, Cmd.none, Stay )

        CreateTable ->
            beginOnline Host model

        JoinTable ->
            let
                code =
                    String.toLower (String.trim model.onlineCode)
            in
            if String.length code /= 4 then
                ( { model | onlineStatus = "Il codice è di 4 caratteri, lo trovi sul telefono di chi ha creato il tavolo." }
                , Cmd.none
                , Stay
                )

            else
                beginOnline Guest { model | onlineCode = code }

        LeaveTable ->
            leave model

        IncOnlineCpu ->
            if Conn.role model.connection == Just Host && Conn.isLobby model.connection then
                let
                    h =
                        model.host

                    nPeers =
                        List.length (Conn.peers model.connection)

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
            if Conn.role model.connection == Just Host && Conn.isLobby model.connection then
                let
                    peers =
                        Conn.peers model.connection

                    n =
                        List.length peers + model.host.cpuFill
                in
                if n < 2 then
                    ( { model | onlineStatus = "Servono almeno 2 posti al tavolo." }, Cmd.none, Stay )

                else
                    case Conn.step MatchStarted model.connection of
                        Just inMatch ->
                            ( { model | connection = inMatch, onlineStatus = "" }, Cmd.none, StartOnlineMatch )

                        Nothing ->
                            ( model, Cmd.none, Stay )

            else
                ( model, Cmd.none, Stay )

        PeerMsg value ->
            handlePeerMsg value model

        PublishPresence t ->
            case Conn.role model.connection of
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
            if token /= model.hostGoneCheck || not model.hostGoneArmed then
                ( model, Cmd.none, Stay )

            else if Conn.hostPresent (Conn.peers model.connection) then
                ( { model | hostGoneArmed = False }, Cmd.none, Stay )

            else
                tableClosed "Il banco ha lasciato la partita."
                    { model
                        | hostGoneArmed = False
                        , remoteHostId = Nothing
                    }



-- ONLINE HELPERS


beginOnline : Role -> Model -> ( Model, Cmd Msg, Intent )
beginOnline role model =
    let
        name =
            Conn.trimDisplayName model.oname

        ( code, seed1 ) =
            case role of
                Host ->
                    randomCode model.seed

                Guest ->
                    ( model.onlineCode, model.seed )
    in
    case Conn.step (StartJoin role code name) Conn.idle of
        Just joining ->
            let
                next =
                    { model
                        | connection = joining
                        , onlineCode = code
                        , onlineStatus = "Mi collego al tavolo…"
                        , seed = seed1
                        , oname = name
                        , host =
                            case role of
                                Host ->
                                    Host.init

                                Guest ->
                                    model.host
                        , guest = Guest.init
                        , hostRetries =
                            case role of
                                Host ->
                                    model.hostRetries

                                Guest ->
                                    0
                    }
            in
            ( next
            , Ports.peerCmd (Conn.encodeJoin role code name)
            , Stay
            )

        Nothing ->
            ( { model | onlineStatus = "Non riesco a collegarmi, riprova." }, Cmd.none, Stay )


leave : Model -> ( Model, Cmd Msg, Intent )
leave model =
    let
        afterLeave =
            case Conn.step Leave model.connection of
                Just left ->
                    Conn.step Reset left |> Maybe.withDefault Conn.idle

                Nothing ->
                    Conn.step Reset model.connection |> Maybe.withDefault Conn.idle

        leaveCmd =
            case Conn.role model.connection of
                Just Host ->
                    Cmd.batch
                        [ Ports.peerCmd Host.encodeClosedSt
                        , Task.succeed () |> Task.perform (\_ -> PeerLeaveAfterClosed)
                        ]

                _ ->
                    if Conn.isIdle model.connection then
                        Cmd.none

                    else
                        Ports.peerCmd Conn.encodeLeave
    in
    ( { model
        | connection = afterLeave
        , onlineStatus = ""
        , hostRetries = 0
        , host = Host.init
        , guest = Guest.init
        , remoteHostId = Nothing
        , hostGoneArmed = False
        , hostGoneCheck = model.hostGoneCheck + 1
      }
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
                            case Conn.step (Joined peerId) model.connection of
                                Just lobby ->
                                    ( { model
                                        | connection = lobby
                                        , onlineStatus = ""
                                        , hostRetries = 0
                                      }
                                    , Task.perform (\p -> PublishPresence (toFloat (Time.posixToMillis p))) Time.now
                                    , Stay
                                    )

                                Nothing ->
                                    ( model, Cmd.none, Stay )

                        PeersChanged list ->
                            case Conn.step (PeersChanged list) model.connection of
                                Just next ->
                                    syncHostWatch { model | connection = next } list

                                Nothing ->
                                    ( model, Cmd.none, Stay )

                        Leave ->
                            case
                                Conn.step Leave model.connection
                                    |> Maybe.andThen (Conn.step Reset)
                            of
                                Just idleConn ->
                                    ( { model
                                        | connection = idleConn
                                        , onlineStatus = ""
                                        , host = Host.init
                                        , guest = Guest.init
                                      }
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
                    case Conn.step (PeersChanged list) model.connection of
                        Just next ->
                            syncHostWatch { model | connection = next } list

                        Nothing ->
                            ( model, Cmd.none, Stay )

                _ ->
                    ( model, Cmd.none, Stay )

        Ok delta ->
            case Conn.step (PeersChanged delta.peers) model.connection of
                Nothing ->
                    ( model, Cmd.none, Stay )

                Just conn1 ->
                    let
                        h =
                            model.host

                        cpu =
                            max 0 (min h.cpuFill (10 - List.length delta.peers))

                        withCpu =
                            { model | connection = conn1, host = { h | cpuFill = cpu } }
                    in
                    syncHostWatch withCpu delta.peers


syncHostWatch : Model -> List Conn.PeerInfo -> ( Model, Cmd Msg, Intent )
syncHostWatch model peers =
    if Conn.role model.connection /= Just Guest then
        ( model, Cmd.none, Stay )

    else if Conn.hostPresent peers then
        let
            hid =
                peers
                    |> List.filter (\p -> p.role == Just "host" && not p.sameTab)
                    |> List.head
                    |> Maybe.map .peer
        in
        ( { model
            | remoteHostId = hid
            , hostGoneArmed = False
            , hostGoneCheck = model.hostGoneCheck + 1
          }
        , Cmd.none
        , Stay
        )

    else if model.remoteHostId /= Nothing && not model.hostGoneArmed then
        let
            token =
                model.hostGoneCheck + 1
        in
        ( { model | hostGoneArmed = True, hostGoneCheck = token }
        , Process.sleep 5000 |> Task.perform (\_ -> HostGoneCheck token)
        , Stay
        )

    else
        ( model, Cmd.none, Stay )


tableClosed : String -> Model -> ( Model, Cmd Msg, Intent )
tableClosed status model =
    let
        clearWatch m =
            { m
                | remoteHostId = Nothing
                , hostGoneArmed = False
                , hostGoneCheck = m.hostGoneCheck + 1
            }
    in
    case Conn.step HostDeparted model.connection of
        Just gone ->
            ( clearWatch
                { model
                    | connection = gone
                    , onlineStatus = status
                    , guest = Guest.init
                }
            , Cmd.none
            , Stay
            )

        Nothing ->
            case Conn.step SnapshotClosed model.connection of
                Just gone ->
                    ( clearWatch
                        { model
                            | connection = gone
                            , onlineStatus = status
                            , guest = Guest.init
                        }
                    , Cmd.none
                    , Stay
                    )

                Nothing ->
                    ( clearWatch
                        { model
                            | onlineStatus = status
                            , guest = Guest.init
                        }
                    , Cmd.none
                    , Stay
                    )


handleJoinFailed : String -> Model -> ( Model, Cmd Msg, Intent )
handleJoinFailed err model =
    case ( Conn.role model.connection, err ) of
        ( Just Host, "taken" ) ->
            if model.hostRetries < 3 then
                let
                    ( code, seed1 ) =
                        randomCode model.seed

                    name =
                        Conn.trimDisplayName model.oname

                    next =
                        { model
                            | seed = seed1
                            , onlineCode = code
                            , hostRetries = model.hostRetries + 1
                            , onlineStatus = "Mi collego al tavolo…"
                            , connection =
                                Conn.step (StartJoin Host code name) Conn.idle
                                    |> Maybe.withDefault model.connection
                        }
                in
                ( next, Ports.peerCmd (Conn.encodeJoin Host code name), Stay )

            else
                resetJoin model "Non riesco a creare il tavolo, riprova tra poco."

        ( _, "nohost" ) ->
            resetJoin model "Nessun tavolo aperto con questo codice. Controlla il codice e che il banco abbia la pagina aperta."

        ( _, "taken" ) ->
            resetJoin model "Codice già in uso, riprova."

        _ ->
            resetJoin model "Non riesco a collegarmi. Controlla la connessione e riprova; se sei su rete mobile, prova col Wi-Fi."


resetJoin : Model -> String -> ( Model, Cmd Msg, Intent )
resetJoin model status =
    ( { model
        | connection = Conn.idle
        , onlineStatus = status
        , hostRetries = 0
      }
    , Cmd.none
    , Stay
    )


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
            Conn.isLobby model.connection || Conn.isJoining model.connection

        lobbyPeers =
            Conn.peers model.connection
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
            Maybe.withDefault model.onlineCode (Conn.code model.connection)
                |> String.toUpper

        isHost =
            Conn.role model.connection == Just Host
    in
    if Conn.isHostGone model.connection then
        div [ Attr.class "opt", Attr.id "onlinep" ]
            [ h2 [] [ text "Tavolo chiuso" ]
            , p [ Attr.class "warn" ] [ text model.onlineStatus ]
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
                    (if Conn.isJoining model.connection then
                        model.onlineStatus

                     else
                        ""
                    )
                ]
            , if isHost && Conn.isLobby model.connection then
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
                    , Attr.value model.onlineCode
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
            , p [ Attr.class "warn", Attr.id "ostat" ] [ text model.onlineStatus ]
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
