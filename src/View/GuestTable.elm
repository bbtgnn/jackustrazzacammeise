module View.GuestTable exposing
    ( Chrome
    , Config
    , ConnSlice
    , State
    , view
    )

{-| Guest Snapshot felt — never takes Match.
-}

import Anim.Engine.Transition as Transition
import Html exposing (Html, b, button, div, header, li, main_, ol, p, small, span, text)
import Html as Html
import Html.Attributes as Attr
import Html.Events as Events
import Local.Fx as Fx
import Local.Session as Session
import Local.Settings exposing (Settings)
import Local.Ui as Ui
import Online.Guest as Guest
import Online.Protocol as Protocol
import Page.Table.Shared as Shared


type alias ConnSlice =
    { me : Maybe String
    , code : Maybe String
    , peersN : Int
    , onlineCode : String
    }


type alias Chrome =
    { displayTl : Float
    , paused : Bool
    , menuOpen : Bool
    , slapId : Maybe Int
    , swapSel : Maybe Int
    , fxOverlay : Fx.Overlay
    , motion : Transition.AnimState
    , reducedMotion : Bool
    , settings : Settings
    , winnerName : Maybe String
    }


type alias State =
    { snap : Protocol.Snapshot
    , chrome : Chrome
    , conn : ConnSlice
    }


type alias Config msg =
    { humanTap : msg
    , pauseMenu : msg
    , resume : msg
    , leaveTable : msg
    , pickTarget : Int -> msg
    , playDrawn : Int -> msg
    , swapToggle : Int -> msg
    , swapFinish : msg
    , setAuto : Bool -> msg
    , guestRequestPause : msg
    , guestDismissMenu : msg
    , motionMsg : Transition.AnimMsg -> msg
    }


view : Config msg -> State -> Html msg
view cfg state =
    let
        snap =
            state.snap

        chrome =
            state.chrome

        meId =
            Maybe.withDefault "" state.conn.me

        n =
            List.length snap.pl

        me =
            Guest.mySeat meId snap |> Maybe.withDefault 0

        myWait =
            snap.w >= 0 && Guest.mine meId snap.w snap

        displayTl =
            chrome.displayTl

        codeLabel =
            Maybe.withDefault state.conn.onlineCode state.conn.code
                |> String.toUpper

        peersN =
            state.conn.peersN

        fxChrome =
            { fxOverlay = chrome.fxOverlay
            , motion = chrome.motion
            , reducedMotion = chrome.reducedMotion
            , settingsTk = chrome.settings.tk
            }
    in
    main_ [ Attr.id "game", Attr.class "shell game" ]
        [ header [ Attr.class "top" ]
            [ div [ Attr.class "tbox" ]
                [ span
                    [ Attr.id "tm"
                    , Attr.classList [ ( "low", displayTl <= 30 && not snap.ov ) ]
                    ]
                    [ text
                        (if snap.ph == "timer" || snap.te then
                            "0:00"

                         else
                            Session.formatTimer (floor displayTl)
                        )
                    ]
                , small [ Attr.id "tx" ]
                    [ text (String.fromInt snap.x ++ " da scartare") ]
                ]
            , button [ Attr.type_ "button", Attr.id "pause", Attr.class "ic", Attr.attribute "aria-label" "Pausa e menu", Events.onClick cfg.pauseMenu ] [ text "II" ]
            ]
        , div [ Attr.id "felt", Attr.class "felt" ]
            (List.indexedMap (guestSeatChip cfg state n me meId) snap.pl
                ++ [ div [ Attr.class "mid" ]
                        [ div [ Attr.id "pile", Attr.class "pile" ]
                            (if List.isEmpty snap.top then
                                [ div [ Attr.class "empty" ] [ text "mazzo\nvuoto" ] ]

                             else
                                List.indexedMap (\i c -> Shared.viewCardArr chrome.slapId c i) snap.top
                            )
                        , div [ Attr.id "cnt", Attr.class "cnt" ]
                            [ text
                                (String.fromInt snap.cn
                                    ++ (if snap.cn == 1 then
                                            " carta al centro"

                                        else
                                            " carte al centro"
                                       )
                                    ++ (if snap.bu > 0 then
                                            " · " ++ String.fromInt snap.bu ++ " bruciate"

                                        else
                                            ""
                                       )
                                )
                            ]
                        ]
                   ]
                ++ Shared.takeFlyNodes fxChrome n me
            )
        , div
            [ Attr.id "claim"
            , Attr.classList [ ( "claim", True ), ( "hot", snap.hot ) ]
            ]
            [ text snap.cl ]
        , ol [ Attr.id "log", Attr.class "log" ]
            (List.map (\line -> li [] [ text line ]) snap.lg)
        , button
            [ Attr.type_ "button"
            , Attr.id "act"
            , Attr.class "act"
            , Attr.disabled (not myWait || snap.pa || chrome.menuOpen)
            , Events.onClick cfg.humanTap
            ]
            [ span [ Attr.class "back" ] []
            , span [ Attr.class "al" ]
                [ b [ Attr.id "aw" ]
                    [ text
                        (if myWait then
                            "Tocca a te!"

                         else if snap.ov then
                            "Partita finita"

                         else if snap.ph == "timer" then
                            "Scarto del timer"

                         else if snap.ph == "jack" then
                            "Scarti del Jack Rosso"

                         else
                            case List.drop snap.tu snap.pl |> List.head of
                                Just p ->
                                    "Turno di " ++ p.n

                                Nothing ->
                                    ""
                        )
                    ]
                , small [ Attr.id "as" ]
                    [ text
                        (if myWait then
                            if String.isEmpty snap.ws then
                                "Tocca per scartare"

                            else
                                snap.ws

                         else if snap.pa then
                            "In pausa"

                         else if snap.md then
                            "Si aspetta una scelta…"

                         else
                            case List.drop snap.tu snap.pl |> List.head of
                                Just p ->
                                    if p.cpu then
                                        "Gioca la CPU…"

                                    else if snap.w >= 0 then
                                        "Aspettiamo che scarti…"

                                    else
                                        ""

                                Nothing ->
                                    ""
                        )
                    ]
                ]
            , span [ Attr.id "ac", Attr.class "acn" ]
                [ text
                    (case List.drop (if myWait then snap.w else snap.tu) snap.pl |> List.head of
                        Just p ->
                            if p.c >= 0 then
                                String.fromInt p.c

                            else
                                ""

                        Nothing ->
                            ""
                    )
                ]
            , span [ Attr.id "acb" ] [ text "" ]
            ]
        , p [ Attr.id "net", Attr.class "note" ]
            [ text
                ("Online · tavolo "
                    ++ codeLabel
                    ++ " · "
                    ++ String.fromInt peersN
                    ++ (if peersN == 1 then
                            " collegato"

                        else
                            " collegati"
                       )
                    ++ (if Guest.mySeat meId snap == Nothing then
                            " · stai guardando"

                        else
                            ""
                       )
                )
            ]
        , Shared.fxOverlays fxChrome cfg.motionMsg
        , guestPromptOverlay cfg state meId
        , if snap.pa && not chrome.menuOpen then
            guestPauseOverlay cfg state meId

          else
            text ""
        , if chrome.menuOpen then
            guestMenuOverlay cfg state meId

          else
            text ""
        ]


guestSeatChip : Config msg -> State -> Int -> Int -> String -> Int -> Protocol.SeatView -> Html msg
guestSeatChip cfg state n me meId i seat =
    let
        snap =
            state.snap

        chrome =
            state.chrome

        pos =
            Fx.seatPct n me i

        alive =
            seat.c >= 0

        layers =
            if alive && seat.c > 0 then
                min 12 (ceiling (toFloat seat.c / 4))

            else
                0

        canTap =
            snap.w == i && Guest.mine meId i snap && not snap.pa

        takeHere =
            case chrome.fxOverlay.take of
                Just t ->
                    t.owner == i

                Nothing ->
                    False

        takeN =
            case chrome.fxOverlay.take of
                Just t ->
                    t.n

                Nothing ->
                    0
    in
    div
        ([ Attr.classList
            [ ( "seat", True )
            , ( "hum", not seat.cpu )
            , ( "me", Guest.mine meId i snap )
            , ( "turn", alive && i == snap.tu && not snap.ov )
            , ( "out", not alive )
            , ( "mine", canTap )
            , ( "got", takeHere )
            ]
         , Attr.attribute "data-seat" (String.fromInt i)
         , Attr.style "left" (String.fromFloat pos.x ++ "%")
         , Attr.style "top" (String.fromFloat pos.y ++ "%")
         ]
            ++ (if canTap then
                    [ Events.onClick cfg.humanTap ]

                else
                    []
               )
        )
        [ div
            [ Attr.classList
                [ ( "dk", True )
                , ( "none", layers == 0 )
                ]
            ]
            (List.range 0 (layers - 1)
                |> List.map (\k -> Html.node "i" [ Attr.style "--k" (String.fromInt k) ] [])
            )
        , if takeHere then
            span [ Attr.class "fl" ] [ text ("+" ++ String.fromInt takeN) ]

          else
            text ""
        , div [ Attr.class "np" ]
            [ span [ Attr.class "nm" ] [ text seat.n ]
            , span [ Attr.class "ct" ]
                [ text
                    (if alive then
                        String.fromInt seat.c

                     else
                        "fuori"
                    )
                ]
            , span [ Attr.class "cdw" ] [ text "" ]
            ]
        ]


guestPromptOverlay : Config msg -> State -> String -> Html msg
guestPromptOverlay cfg state meId =
    let
        snap =
            state.snap

        chrome =
            state.chrome
    in
    case snap.pr of
        Nothing ->
            text ""

        Just pr ->
            let
                seat =
                    case pr of
                        Protocol.PromptReg r ->
                            r.seat

                        Protocol.PromptSwap s ->
                            s.seat
            in
            if not (Guest.mine meId seat snap) || snap.pa || chrome.menuOpen then
                text ""

            else
                case pr of
                    Protocol.PromptReg r ->
                        let
                            d =
                                Ui.dialogSpec "prompt-rg-title"
                        in
                        div [ Attr.class "ov" ]
                            [ div (Shared.dialogAttrs chrome.motion cfg.motionMsg d)
                                [ Shared.dialogTitle d "Carta Regolamento"
                                , case r.stage of
                                    "pick" ->
                                        div []
                                            [ p []
                                                [ text
                                                    ("Pesca da "
                                                        ++ Maybe.withDefault "?" r.tn
                                                        ++ (case r.left of
                                                                Just left ->
                                                                    " (" ++ String.fromInt left ++ " rimaste)"

                                                                Nothing ->
                                                                    ""
                                                           )
                                                    )
                                                ]
                                            , div [ Attr.class "backs" ]
                                                (List.range 0 (Maybe.withDefault 0 r.tc - 1)
                                                    |> List.map
                                                        (\idx ->
                                                            button
                                                                [ Attr.type_ "button"
                                                                , Attr.class "bk"
                                                                , Attr.attribute "aria-label" (Ui.regBackLabel idx)
                                                                , Events.onClick (cfg.pickTarget idx)
                                                                ]
                                                                [ small [] [ text (String.fromInt (idx + 1)) ] ]
                                                        )
                                                )
                                            ]

                                    _ ->
                                        div []
                                            [ p [] [ text "Scegli quale carta giocare" ]
                                            , div [ Attr.class "pick" ]
                                                (List.indexedMap
                                                    (\idx ( card, from ) ->
                                                        button
                                                            [ Attr.type_ "button"
                                                            , Attr.class "pk"
                                                            , Attr.attribute "aria-label" ("Gioca carta da " ++ from)
                                                            , Events.onClick (cfg.playDrawn idx)
                                                            ]
                                                            [ Shared.viewCardArr Nothing card 0
                                                            , small [] [ text from ]
                                                            ]
                                                    )
                                                    r.cards
                                                )
                                            ]
                                ]
                            ]

                    Protocol.PromptSwap sp ->
                        let
                            d =
                                Ui.dialogSpec "prompt-swap-title"
                        in
                        div [ Attr.class "ov" ]
                            [ div (Shared.dialogAttrs chrome.motion cfg.motionMsg d)
                                [ Shared.dialogTitle d "Jack Rosso"
                                , p [] [ text "Tocca due mazzi per scambiarli, poi Fatto." ]
                                , div [ Attr.class "sw" ]
                                    (List.map
                                        (\j ->
                                            let
                                                selected =
                                                    chrome.swapSel == Just j

                                                nm =
                                                    List.drop j snap.pl
                                                        |> List.head
                                                        |> Maybe.map .n
                                                        |> Maybe.withDefault "?"

                                                count =
                                                    List.drop j snap.pl
                                                        |> List.head
                                                        |> Maybe.map .c
                                                        |> Maybe.withDefault 0
                                            in
                                            button
                                                [ Attr.type_ "button"
                                                , Attr.classList [ ( "swb", True ), ( "sel", selected ) ]
                                                , Attr.attribute "aria-label" (Ui.swapDeckLabel nm)
                                                , Attr.attribute "aria-pressed"
                                                    (if selected then
                                                        "true"

                                                     else
                                                        "false"
                                                    )
                                                , Events.onClick (cfg.swapToggle j)
                                                ]
                                                [ span [] [ text nm ]
                                                , b [] [ text (String.fromInt count) ]
                                                ]
                                        )
                                        sp.el
                                    )
                                , button [ Attr.type_ "button", Attr.class "big", Events.onClick cfg.swapFinish ] [ text "Fatto" ]
                                ]
                            ]


guestPauseOverlay : Config msg -> State -> String -> Html msg
guestPauseOverlay cfg state meId =
    let
        snap =
            state.snap

        chrome =
            state.chrome

        d =
            Ui.dialogSpec "pause-title"

        minePz =
            snap.pi >= 0 && Guest.mine meId snap.pi snap
    in
    div [ Attr.class "ov" ]
        [ div (Shared.dialogAttrs chrome.motion cfg.motionMsg d)
            [ Shared.dialogTitle d "Pausa"
            , p []
                [ text
                    (if String.isEmpty snap.pz then
                        "Partita in pausa. Si riparte da sola entro 10 secondi."

                     else
                        snap.pz ++ " ha messo in pausa. Si riparte da sola entro 10 secondi."
                    )
                ]
            , if minePz then
                button [ Attr.type_ "button", Attr.class "big", Events.onClick cfg.resume ] [ text "Riprendi" ]

              else
                text ""
            ]
        ]


guestMenuOverlay : Config msg -> State -> String -> Html msg
guestMenuOverlay cfg state meId =
    let
        snap =
            state.snap

        chrome =
            state.chrome

        d =
            Ui.dialogSpec "pause-title"

        my =
            Guest.mySeat meId snap

        au =
            case my of
                Just i ->
                    List.drop i snap.pl |> List.head |> Maybe.map .au |> Maybe.withDefault False

                Nothing ->
                    False
    in
    div [ Attr.class "ov" ]
        [ div (Shared.dialogAttrs chrome.motion cfg.motionMsg d)
            [ Shared.dialogTitle d "Menu"
            , case my of
                Just _ ->
                    div [ Attr.class "opt" ]
                        [ span [] [ text "Autoplay" ]
                        , div [ Attr.class "seg" ]
                            [ Shared.segBool False "Tocchi tu" (not au) (cfg.setAuto False)
                            , Shared.segBool True "Automatico" au (cfg.setAuto True)
                            ]
                        ]

                Nothing ->
                    text ""
            , p [] [ text "La pausa dura al massimo 10 secondi. Se esci dal tavolo, al tuo posto gioca la CPU." ]
            , div [ Attr.class "row" ]
                ((case my of
                    Just _ ->
                        [ button [ Attr.type_ "button", Attr.class "big alt", Events.onClick cfg.guestRequestPause ] [ text "Pausa" ] ]

                    Nothing ->
                        []
                 )
                    ++ [ button [ Attr.type_ "button", Attr.class "big", Events.onClick cfg.guestDismissMenu ] [ text "Resta" ]
                       , button [ Attr.type_ "button", Attr.class "ghost", Events.onClick cfg.leaveTable ] [ text "Esci dal tavolo" ]
                       ]
                )
            ]
        ]
