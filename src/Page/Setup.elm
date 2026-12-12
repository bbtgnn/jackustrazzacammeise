module Page.Setup exposing
    ( Intent(..)
    , Mode(..)
    , Model
    , Msg(..)
    , init
    , update
    , view
    )

{-| Local/online setup form: Model/Msg/update/view.
Form msgs stay here; leaving Setup is a tagged Intent for the root.
-}

import Domain
import Html exposing (Html, br, button, div, h1, h2, input, li, main_, p, section, span, text)
import Html as Html
import Html.Attributes as Attr
import Html.Events as Events
import Local.Settings as Settings exposing (Settings, Speed)
import Online.Connection as Conn exposing (Connection, Role(..))
import Online.Guest as Guest
import Online.Host as Host
import View.Shared as Shared



-- MODEL


type Mode
    = Local
    | Online


type alias Model =
    { mode : Mode
    , settings : Settings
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


init : Model
init =
    { mode = Local
    , settings = Settings.defaults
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



-- MSG / INTENT


type Msg
    = SetMode Mode
    | IncPlayers
    | DecPlayers
    | NameInput Int String
    | ToggleCpu Int
    | SetSpeed Speed
    | SetTk Speed
    | SetAuto Bool
    | SetSound Bool
    | IncMin
    | DecMin
    | OnlineNameInput String
    | OnlineCodeInput String
    | StartMatch
    | CreateTable
    | JoinTable
    | LeaveTable
    | IncOnlineCpu
    | DecOnlineCpu
    | StartOnlineMatch


type Intent
    = NoIntent
    | RequestStartLocal
    | RequestCreateTable
    | RequestJoinTable
    | RequestLeaveTable
    | RequestStartOnlineMatch



-- UPDATE


update : Msg -> Model -> ( Model, Intent )
update msg model =
    case msg of
        SetMode mode ->
            ( { model
                | mode = mode
                , settings = setMode mode model.settings
              }
            , NoIntent
            )

        IncPlayers ->
            ( setCount (List.length model.settings.players + 1) model, NoIntent )

        DecPlayers ->
            ( setCount (List.length model.settings.players - 1) model, NoIntent )

        NameInput i name ->
            ( mapPlayer i (\p -> { p | name = String.left 12 name }) model, NoIntent )

        ToggleCpu i ->
            ( mapPlayer i (\p -> { p | cpu = not p.cpu }) model, NoIntent )

        SetSpeed speed ->
            ( mapSettings (\s -> { s | speed = speed }) model, NoIntent )

        SetTk tk ->
            ( mapSettings (\s -> { s | tk = tk }) model, NoIntent )

        SetAuto auto ->
            ( mapSettings (\s -> { s | auto = auto }) model, NoIntent )

        SetSound sound ->
            ( mapSettings (\s -> { s | sound = sound }) model, NoIntent )

        IncMin ->
            ( bumpMin 1 model, NoIntent )

        DecMin ->
            ( bumpMin -1 model, NoIntent )

        OnlineNameInput name ->
            ( mapSettings (\s -> { s | oname = String.left 12 name }) model, NoIntent )

        OnlineCodeInput code ->
            ( { model | onlineCode = String.left 4 (String.toLower code) }, NoIntent )

        StartMatch ->
            ( model, RequestStartLocal )

        CreateTable ->
            ( model, RequestCreateTable )

        JoinTable ->
            ( model, RequestJoinTable )

        LeaveTable ->
            ( model, RequestLeaveTable )

        IncOnlineCpu ->
            let
                h =
                    model.host
            in
            ( { model | host = { h | cpuFill = min 8 (h.cpuFill + 1) } }, NoIntent )

        DecOnlineCpu ->
            let
                h =
                    model.host
            in
            ( { model | host = { h | cpuFill = max 0 (h.cpuFill - 1) } }, NoIntent )

        StartOnlineMatch ->
            ( model, RequestStartOnlineMatch )



-- VIEW


view : (Msg -> msg) -> Model -> Html msg
view toMsg model =
    let
        s =
            model.settings

        n =
            List.length s.players

        band =
            defaultMin n

        mins =
            Maybe.withDefault band s.min
    in
    main_ [ Attr.id "setup", Attr.class "shell", Attr.attribute "aria-label" Domain.brand ]
        [ section [ Attr.class "hero" ]
            [ div [ Attr.class "fan", Attr.attribute "aria-hidden" "true" ]
                [ div [ Attr.class "card jk" ] [ text "JOLLY" ]
                , div [ Attr.class "card red" ] [ text "J♦" ]
                , div [ Attr.class "card rg" ] [ text "§" ]
                ]
            , h1 []
                [ text "Jack U'Strazze"
                , br [] []
                , text "Cammeise"
                ]
            , p [ Attr.class "lead" ]
                [ text "Da 2 a 10 giocatori, due mazzi da Scala 40 con i jolly e le carte regolamento. Giochi contro la CPU, passandovi il telefono oppure online, ognuno dal suo." ]
            ]
        , section [ Attr.class "panel" ]
            [ div [ Attr.class "seg mode", Attr.id "mode" ]
                [ modeButton toMsg Local "Su questo telefono" (model.mode == Local)
                , modeButton toMsg Online "Gioca online" (model.mode == Online)
                ]
            , case model.mode of
                Local ->
                    div [ Attr.class "opt", Attr.id "localp" ]
                        [ h2 [] [ text "Giocatori" ]
                        , div [ Attr.class "stp" ]
                            [ button [ Attr.type_ "button", Attr.attribute "aria-label" "Meno giocatori", Events.onClick (toMsg DecPlayers) ] [ text "−" ]
                            , Html.node "output" [ Attr.id "np" ] [ text (String.fromInt n) ]
                            , button [ Attr.type_ "button", Attr.attribute "aria-label" "Più giocatori", Events.onClick (toMsg IncPlayers) ] [ text "+" ]
                            ]
                        , div [ Attr.id "plist", Attr.class "opt" ]
                            (List.indexedMap (playerRow toMsg) s.players)
                        , p [ Attr.class "note" ]
                            [ text "Tocca CPU o Umano per decidere chi gioca davvero. Con più umani vi passate il telefono." ]
                        ]

                Online ->
                    viewOnlinePanel toMsg model
            , div [ Attr.id "timerp", Attr.class "opt" ]
                [ h2 [] [ text "Timer" ]
                , div [ Attr.class "stp" ]
                    [ button [ Attr.type_ "button", Attr.attribute "aria-label" "Meno minuti", Events.onClick (toMsg DecMin) ] [ text "−" ]
                    , Html.node "output" [ Attr.id "tmin" ] [ text (String.fromInt mins ++ " min") ]
                    , button [ Attr.type_ "button", Attr.attribute "aria-label" "Più minuti", Events.onClick (toMsg IncMin) ] [ text "+" ]
                    ]
                , p [ Attr.class "note", Attr.id "tnote" ]
                    [ text ("Da regolamento con " ++ String.fromInt n ++ " giocatori: " ++ String.fromInt band ++ " minuti.") ]
                ]
            , h2 [] [ text "Opzioni" ]
            , Shared.speedSeg "Velocità della CPU" s.speed (toMsg << SetSpeed)
            , Shared.speedSeg "Velocità delle prese" s.tk (toMsg << SetTk)
            , div [ Attr.class "opt", Attr.id "autop" ]
                [ span [] [ text "Il tuo scarto" ]
                , div [ Attr.class "seg" ]
                    [ Shared.segBool False "Tocchi tu" (not s.auto) (toMsg (SetAuto False))
                    , Shared.segBool True "Automatico" s.auto (toMsg (SetAuto True))
                    ]
                ]
            , div [ Attr.class "opt" ]
                [ span [] [ text "Suoni" ]
                , div [ Attr.class "seg" ]
                    [ Shared.segBool True "Sì" s.sound (toMsg (SetSound True))
                    , Shared.segBool False "No" (not s.sound) (toMsg (SetSound False))
                    ]
                ]
            , if model.mode == Local then
                button [ Attr.type_ "button", Attr.id "go", Attr.class "big", Events.onClick (toMsg StartMatch) ] [ text "Si gioca!" ]

              else
                text ""
            ]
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
                        , Events.onClick (toMsg StartOnlineMatch)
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
                    , Attr.value model.settings.oname
                    , Events.onInput (toMsg << OnlineNameInput)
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
                    , Events.onInput (toMsg << OnlineCodeInput)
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


playerRow : (Msg -> msg) -> Int -> Settings.PlayerSetup -> Html msg
playerRow toMsg i p =
    div [ Attr.class "prow" ]
        [ input
            [ Attr.class "tx"
            , Attr.type_ "text"
            , Attr.value p.name
            , Attr.maxlength 12
            , Attr.attribute "aria-label" ("Nome giocatore " ++ String.fromInt (i + 1))
            , Events.onInput (\name -> toMsg (NameInput i name))
            ]
            []
        , button
            [ Attr.type_ "button"
            , Attr.classList [ ( "tog", True ), ( "on", not p.cpu ) ]
            , Events.onClick (toMsg (ToggleCpu i))
            ]
            [ text
                (if p.cpu then
                    "CPU"

                 else
                    "Umano"
                )
            ]
        ]


modeButton : (Msg -> msg) -> Mode -> String -> Bool -> Html msg
modeButton toMsg mode label pressed =
    button
        [ Attr.type_ "button"
        , Attr.attribute "aria-pressed"
            (if pressed then
                "true"

             else
                "false"
            )
        , Events.onClick (toMsg (SetMode mode))
        ]
        [ text label ]



-- HELPERS


setMode : Mode -> Settings -> Settings
setMode mode s =
    { s
        | mode =
            case mode of
                Local ->
                    "local"

                Online ->
                    "online"
    }


mapSettings : (Settings -> Settings) -> Model -> Model
mapSettings f model =
    { model | settings = f model.settings }


setCount : Int -> Model -> Model
setCount n model =
    { model | settings = Settings.clampRoster n model.settings }


mapPlayer : Int -> (Settings.PlayerSetup -> Settings.PlayerSetup) -> Model -> Model
mapPlayer i f model =
    let
        s =
            model.settings

        players =
            List.indexedMap
                (\j p ->
                    if j == i then
                        f p

                    else
                        p
                )
                s.players
    in
    { model | settings = { s | players = players } }


bumpMin : Int -> Model -> Model
bumpMin delta model =
    let
        s =
            model.settings

        n =
            List.length s.players

        band =
            defaultMin n

        cur =
            Maybe.withDefault band s.min

        next =
            clamp 1 30 (cur + delta)
    in
    { model | settings = { s | min = Just next } }


defaultMin : Int -> Int
defaultMin n =
    if n <= 2 then
        8

    else if n <= 5 then
        10

    else if n <= 8 then
        12

    else
        15
