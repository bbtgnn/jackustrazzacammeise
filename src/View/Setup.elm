module View.Setup exposing
    ( Config
    , Mode(..)
    , State
    , view
    )

{-| Setup shell + local roster + online create/join/lobby panel.
-}

import Domain
import Html exposing (Html, br, button, div, h1, h2, input, li, main_, p, section, span, text)
import Html as Html
import Html.Attributes as Attr
import Html.Events as Events
import Local.Settings as Settings exposing (Settings, Speed)
import Online.Connection as Conn exposing (Connection, Role(..))
import View.Shared as Shared


type Mode
    = Local
    | Online


type alias State =
    { mode : Mode
    , settings : Settings
    , onlineCode : String
    , onlineStatus : String
    , connection : Connection
    , hostCpuFill : Int
    }


type alias Config msg =
    { setMode : Mode -> msg
    , incPlayers : msg
    , decPlayers : msg
    , nameInput : Int -> String -> msg
    , toggleCpu : Int -> msg
    , setSpeed : Speed -> msg
    , setTk : Speed -> msg
    , setAuto : Bool -> msg
    , setSound : Bool -> msg
    , incMin : msg
    , decMin : msg
    , startMatch : msg
    , onlineNameInput : String -> msg
    , onlineCodeInput : String -> msg
    , createTable : msg
    , joinTable : msg
    , leaveTable : msg
    , incOnlineCpu : msg
    , decOnlineCpu : msg
    , startOnlineMatch : msg
    }


view : Config msg -> State -> Html msg
view cfg state =
    let
        s =
            state.settings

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
                [ modeButton cfg Local "Su questo telefono" (state.mode == Local)
                , modeButton cfg Online "Gioca online" (state.mode == Online)
                ]
            , case state.mode of
                Local ->
                    div [ Attr.class "opt", Attr.id "localp" ]
                        [ h2 [] [ text "Giocatori" ]
                        , div [ Attr.class "stp" ]
                            [ button [ Attr.type_ "button", Attr.attribute "aria-label" "Meno giocatori", Events.onClick cfg.decPlayers ] [ text "−" ]
                            , Html.node "output" [ Attr.id "np" ] [ text (String.fromInt n) ]
                            , button [ Attr.type_ "button", Attr.attribute "aria-label" "Più giocatori", Events.onClick cfg.incPlayers ] [ text "+" ]
                            ]
                        , div [ Attr.id "plist", Attr.class "opt" ]
                            (List.indexedMap (playerRow cfg) s.players)
                        , p [ Attr.class "note" ]
                            [ text "Tocca CPU o Umano per decidere chi gioca davvero. Con più umani vi passate il telefono." ]
                        ]

                Online ->
                    viewOnlinePanel cfg state
            , div [ Attr.id "timerp", Attr.class "opt" ]
                [ h2 [] [ text "Timer" ]
                , div [ Attr.class "stp" ]
                    [ button [ Attr.type_ "button", Attr.attribute "aria-label" "Meno minuti", Events.onClick cfg.decMin ] [ text "−" ]
                    , Html.node "output" [ Attr.id "tmin" ] [ text (String.fromInt mins ++ " min") ]
                    , button [ Attr.type_ "button", Attr.attribute "aria-label" "Più minuti", Events.onClick cfg.incMin ] [ text "+" ]
                    ]
                , p [ Attr.class "note", Attr.id "tnote" ]
                    [ text ("Da regolamento con " ++ String.fromInt n ++ " giocatori: " ++ String.fromInt band ++ " minuti.") ]
                ]
            , h2 [] [ text "Opzioni" ]
            , Shared.speedSeg "Velocità della CPU" s.speed cfg.setSpeed
            , Shared.speedSeg "Velocità delle prese" s.tk cfg.setTk
            , div [ Attr.class "opt", Attr.id "autop" ]
                [ span [] [ text "Il tuo scarto" ]
                , div [ Attr.class "seg" ]
                    [ Shared.segBool False "Tocchi tu" (not s.auto) (cfg.setAuto False)
                    , Shared.segBool True "Automatico" s.auto (cfg.setAuto True)
                    ]
                ]
            , div [ Attr.class "opt" ]
                [ span [] [ text "Suoni" ]
                , div [ Attr.class "seg" ]
                    [ Shared.segBool True "Sì" s.sound (cfg.setSound True)
                    , Shared.segBool False "No" (not s.sound) (cfg.setSound False)
                    ]
                ]
            , if state.mode == Local then
                button [ Attr.type_ "button", Attr.id "go", Attr.class "big", Events.onClick cfg.startMatch ] [ text "Si gioca!" ]

              else
                text ""
            ]
        ]


viewOnlinePanel : Config msg -> State -> Html msg
viewOnlinePanel cfg state =
    let
        inLobby =
            Conn.isLobby state.connection || Conn.isJoining state.connection

        lobbyPeers =
            Conn.peers state.connection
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
            Maybe.withDefault state.onlineCode (Conn.code state.connection)
                |> String.toUpper

        isHost =
            Conn.role state.connection == Just Host
    in
    if Conn.isHostGone state.connection then
        div [ Attr.class "opt", Attr.id "onlinep" ]
            [ h2 [] [ text "Tavolo chiuso" ]
            , p [ Attr.class "warn" ] [ text state.onlineStatus ]
            , button [ Attr.type_ "button", Attr.class "ghost", Events.onClick cfg.leaveTable ] [ text "Torna al setup" ]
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
                    (if Conn.isJoining state.connection then
                        state.onlineStatus

                     else
                        ""
                    )
                ]
            , if isHost && Conn.isLobby state.connection then
                div [ Attr.id "lhost", Attr.class "opt" ]
                    [ div [ Attr.class "stp" ]
                        [ button
                            [ Attr.type_ "button"
                            , Attr.id "cm"
                            , Attr.attribute "aria-label" "Meno CPU"
                            , Events.onClick cfg.decOnlineCpu
                            ]
                            [ text "−" ]
                        , Html.node "output" [ Attr.id "cn" ] [ text (String.fromInt state.hostCpuFill) ]
                        , button
                            [ Attr.type_ "button"
                            , Attr.id "cp"
                            , Attr.attribute "aria-label" "Più CPU"
                            , Events.onClick cfg.incOnlineCpu
                            ]
                            [ text "+" ]
                        ]
                    , p [ Attr.class "note" ] [ text "CPU di riempimento al tavolo." ]
                    , button
                        [ Attr.type_ "button"
                        , Attr.id "lstart"
                        , Attr.class "big"
                        , Attr.disabled (List.length lobbyPeers + state.hostCpuFill < 2)
                        , Events.onClick cfg.startOnlineMatch
                        ]
                        [ text "Si gioca!" ]
                    ]

              else
                text ""
            , button [ Attr.type_ "button", Attr.id "lleave", Attr.class "ghost", Events.onClick cfg.leaveTable ] [ text "Esci dal tavolo" ]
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
                    , Attr.value state.settings.oname
                    , Events.onInput cfg.onlineNameInput
                    ]
                    []
                ]
            , button
                [ Attr.type_ "button"
                , Attr.id "create"
                , Attr.class "big"
                , Events.onClick cfg.createTable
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
                    , Attr.value state.onlineCode
                    , Events.onInput cfg.onlineCodeInput
                    ]
                    []
                , button
                    [ Attr.type_ "button"
                    , Attr.id "join"
                    , Attr.class "big alt"
                    , Events.onClick cfg.joinTable
                    ]
                    [ text "Entra" ]
                ]
            , p [ Attr.class "warn", Attr.id "ostat" ] [ text state.onlineStatus ]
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


playerRow : Config msg -> Int -> Settings.PlayerSetup -> Html msg
playerRow cfg i p =
    div [ Attr.class "prow" ]
        [ input
            [ Attr.class "tx"
            , Attr.type_ "text"
            , Attr.value p.name
            , Attr.maxlength 12
            , Attr.attribute "aria-label" ("Nome giocatore " ++ String.fromInt (i + 1))
            , Events.onInput (cfg.nameInput i)
            ]
            []
        , button
            [ Attr.type_ "button"
            , Attr.classList [ ( "tog", True ), ( "on", not p.cpu ) ]
            , Events.onClick (cfg.toggleCpu i)
            ]
            [ text
                (if p.cpu then
                    "CPU"

                 else
                    "Umano"
                )
            ]
        ]


modeButton : Config msg -> Mode -> String -> Bool -> Html msg
modeButton cfg mode label pressed =
    button
        [ Attr.type_ "button"
        , Attr.attribute "aria-pressed"
            (if pressed then
                "true"

             else
                "false"
            )
        , Events.onClick (cfg.setMode mode)
        ]
        [ text label ]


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
