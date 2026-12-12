module View.Table exposing
    ( Chrome
    , Config
    , Role(..)
    , State
    , view
    )

{-| Local / Host Match felt — never takes Snapshot.
-}

import Anim.Engine.Transition as Transition
import Domain.Match as Match exposing (Phase(..), Prompt(..), RegStage(..))
import Html exposing (Html, b, button, div, header, li, main_, ol, p, small, span, text)
import Html as Html
import Html.Attributes as Attr
import Html.Events as Events
import Local.Fx as Fx
import Local.Session as Session
import Local.Settings as Settings exposing (Settings, Speed)
import Local.Ui as Ui
import Page.Setup as Setup
import Page.Table.Shared as Shared


type Role
    = Local
    | Host


type alias Chrome =
    { paused : Bool
    , menuOpen : Bool
    , tLeft : Float
    , afkLeft : Maybe Float
    , slapId : Maybe Int
    , log : List String
    , swapSel : Maybe Int
    , fxOverlay : Fx.Overlay
    , motion : Transition.AnimState
    , reducedMotion : Bool
    , settings : Settings
    , role : Role
    , mode : Setup.Mode
    }


type alias State =
    { match : Match.Match
    , chrome : Chrome
    }


type alias Config msg =
    { humanTap : msg
    , pauseMenu : msg
    , resume : msg
    , quitOrLeave : msg
    , pickTarget : Int -> msg
    , playDrawn : Int -> msg
    , swapToggle : Int -> msg
    , swapFinish : msg
    , setSpeed : Speed -> msg
    , setAuto : Bool -> msg
    , motionMsg : Transition.AnimMsg -> msg
    , seatIsAuto : Int -> Bool
    }


view : Config msg -> State -> Html msg
view cfg state =
    let
        m =
            state.match

        chrome =
            state.chrome

        seats =
            Match.seats m

        n =
            List.length seats

        me =
            seats
                |> List.indexedMap Tuple.pair
                |> List.filter (\( _, s ) -> not s.cpu)
                |> List.head
                |> Maybe.map Tuple.first
                |> Maybe.withDefault 0

        turn =
            Match.nextSeat m

        waiting =
            Match.isWaiting m

        claim =
            Session.claimBanner m

        hot =
            claim /= ""

        pile =
            Match.center m

        topCards =
            List.reverse (List.take 5 (List.reverse pile))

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
                    , Attr.classList [ ( "low", chrome.tLeft <= 30 && not (Match.timerExpired m) ) ]
                    ]
                    [ text
                        (if Match.phase m == Match.Timer || Match.timerExpired m then
                            "0:00"

                         else
                            Session.formatTimer (floor chrome.tLeft)
                        )
                    ]
                , small [ Attr.id "tx" ]
                    [ text (String.fromInt (Match.discardX m) ++ " da scartare") ]
                ]
            , button [ Attr.type_ "button", Attr.id "pause", Attr.class "ic", Attr.attribute "aria-label" "Pausa e menu", Events.onClick cfg.pauseMenu ] [ text "II" ]
            ]
        , div [ Attr.id "felt", Attr.class "felt" ]
            (List.indexedMap (seatChip cfg state n me turn) seats
                ++ [ div [ Attr.class "mid" ]
                        [ div [ Attr.id "pile", Attr.class "pile" ]
                            (if List.isEmpty topCards then
                                [ div [ Attr.class "empty" ] [ text "mazzo\nvuoto" ] ]

                             else
                                List.indexedMap (\i c -> Shared.viewCard chrome.slapId c i) topCards
                            )
                        , div [ Attr.id "cnt", Attr.class "cnt" ]
                            [ text
                                (String.fromInt (List.length pile)
                                    ++ (if List.length pile == 1 then
                                            " carta al centro"

                                        else
                                            " carte al centro"
                                       )
                                    ++ (if Match.burned m > 0 then
                                            " · " ++ String.fromInt (Match.burned m) ++ " bruciate"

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
            , Attr.classList [ ( "claim", True ), ( "hot", hot ) ]
            ]
            [ text claim ]
        , ol [ Attr.id "log", Attr.class "log" ]
            (List.map (\line -> li [] [ text line ]) chrome.log)
        , button
            [ Attr.type_ "button"
            , Attr.id "act"
            , Attr.class "act"
            , Attr.disabled (not waiting || chrome.paused)
            , Events.onClick cfg.humanTap
            ]
            [ span [ Attr.class "back" ] []
            , span [ Attr.class "al" ]
                [ b [ Attr.id "aw" ] [ text (actTitle m waiting) ]
                , small [ Attr.id "as" ]
                    [ text
                        (if waiting then
                            "Tocca per scartare"

                         else if chrome.paused then
                            "In pausa"

                         else
                            actSubtitle m
                        )
                    ]
                ]
            , span [ Attr.id "ac", Attr.class "acn" ]
                [ text
                    (seats
                        |> List.drop turn
                        |> List.head
                        |> Maybe.map (\s -> String.fromInt (List.length s.deck))
                        |> Maybe.withDefault ""
                    )
                ]
            , span [ Attr.id "acb" ]
                [ if waiting && not chrome.paused then
                    Shared.afkCountdownBar chrome.afkLeft

                  else
                    text ""
                ]
            ]
        , Shared.fxOverlays fxChrome cfg.motionMsg
        , promptOverlay cfg state
        , if chrome.menuOpen then
            pauseOverlay cfg state

          else
            text ""
        ]


actTitle : Match.Match -> Bool -> String
actTitle m waiting =
    if Match.isOver m then
        "Partita finita"

    else if waiting then
        "Tocca a " ++ Session.seatName m (Match.nextSeat m)

    else
        case Match.phase m of
            Match.Timer ->
                "Scarto del timer"

            Match.Jack ->
                "Scarti del Jack Rosso"

            Match.Play ->
                "Turno di " ++ Session.seatName m (Match.nextSeat m)


actSubtitle : Match.Match -> String
actSubtitle m =
    let
        i =
            Match.nextSeat m

        cpu =
            seatIsCpu m i
    in
    if Match.prompt m /= Nothing then
        "Si aspetta una scelta…"

    else if cpu then
        "Gioca la CPU…"

    else
        "Aspettiamo che scarti…"


seatIsCpu : Match.Match -> Int -> Bool
seatIsCpu m i =
    Match.seats m
        |> List.drop i
        |> List.head
        |> Maybe.map .cpu
        |> Maybe.withDefault True


afkSeatIndex : Chrome -> Match.Match -> Maybe Int
afkSeatIndex chrome m =
    case chrome.afkLeft of
        Nothing ->
            Nothing

        Just _ ->
            if chrome.paused then
                Nothing

            else if Match.isWaiting m then
                Just (Match.nextSeat m)

            else
                Session.promptSeat m


seatChip : Config msg -> State -> Int -> Int -> Int -> Int -> Match.Seat -> Html msg
seatChip cfg state n me turn i seat =
    let
        m =
            state.match

        chrome =
            state.chrome

        pos =
            Fx.seatPct n me i

        alive =
            seat.alive

        layers =
            if alive && List.length seat.deck > 0 then
                min 12 (ceiling (toFloat (List.length seat.deck) / 4))

            else
                0

        canTap =
            Match.isWaiting m && i == turn && not seat.cpu

        showAfk =
            afkSeatIndex chrome m == Just i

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
            , ( "turn", alive && i == turn && not (Match.isOver m) )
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
            [ span [ Attr.class "nm" ] [ text seat.name ]
            , span [ Attr.class "ct" ]
                [ text
                    (if alive then
                        String.fromInt (List.length seat.deck)

                     else
                        "fuori"
                    )
                ]
            , span [ Attr.class "cdw" ]
                [ if showAfk then
                    Shared.afkCountdownBar chrome.afkLeft

                  else
                    text ""
                ]
            ]
        ]


promptOverlay : Config msg -> State -> Html msg
promptOverlay cfg state =
    let
        m =
            state.match

        chrome =
            state.chrome
    in
    case Match.prompt m of
        Nothing ->
            text ""

        Just prompt ->
            let
                seat =
                    Maybe.withDefault -1 (Session.promptSeat m)

                human =
                    not (seatIsCpu m seat) && not (cfg.seatIsAuto seat)
            in
            if not human || chrome.paused then
                text ""

            else
                case prompt of
                    Regolamento r ->
                        let
                            d =
                                Ui.dialogSpec "prompt-rg-title"
                        in
                        div [ Attr.class "ov" ]
                            [ div (Shared.dialogAttrs chrome.motion cfg.motionMsg d)
                                [ Shared.dialogTitle d "Carta Regolamento"
                                , Shared.afkModalBar chrome.afkLeft
                                , case r.stage of
                                    Pick ->
                                        let
                                            t =
                                                List.drop r.ti r.targets |> List.head |> Maybe.withDefault -1

                                            deckLen =
                                                Match.seats m
                                                    |> List.drop t
                                                    |> List.head
                                                    |> Maybe.map (\s -> List.length s.deck)
                                                    |> Maybe.withDefault 0
                                        in
                                        div []
                                            [ p []
                                                [ text
                                                    ("Pesca da "
                                                        ++ Session.seatName m t
                                                        ++ " ("
                                                        ++ String.fromInt r.left
                                                        ++ " rimaste)"
                                                    )
                                                ]
                                            , div [ Attr.class "backs" ]
                                                (List.range 0 (deckLen - 1)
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

                                    RegPlay ->
                                        div []
                                            [ p [] [ text "Scegli quale carta giocare" ]
                                            , div [ Attr.class "pick" ]
                                                (List.indexedMap
                                                    (\idx drawn ->
                                                        button
                                                            [ Attr.type_ "button"
                                                            , Attr.class "pk"
                                                            , Attr.attribute "aria-label"
                                                                ("Gioca carta da " ++ Session.seatName m drawn.from)
                                                            , Events.onClick (cfg.playDrawn idx)
                                                            ]
                                                            [ Shared.viewCard Nothing drawn.card 0
                                                            , small [] [ text (Session.seatName m drawn.from) ]
                                                            ]
                                                    )
                                                    r.drawn
                                                )
                                            ]
                                ]
                            ]

                    Swap sp ->
                        let
                            d =
                                Ui.dialogSpec "prompt-swap-title"
                        in
                        div [ Attr.class "ov" ]
                            [ div (Shared.dialogAttrs chrome.motion cfg.motionMsg d)
                                [ Shared.dialogTitle d "Jack Rosso"
                                , Shared.afkModalBar chrome.afkLeft
                                , p [] [ text "Tocca due mazzi per scambiarli, poi Fatto." ]
                                , div [ Attr.class "sw" ]
                                    (List.map
                                        (\j ->
                                            let
                                                selected =
                                                    chrome.swapSel == Just j

                                                nm =
                                                    Session.seatName m j

                                                count =
                                                    Match.seats m
                                                        |> List.drop j
                                                        |> List.head
                                                        |> Maybe.map (\s -> List.length s.deck)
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
                                        sp.eligible
                                    )
                                , button [ Attr.type_ "button", Attr.class "big", Events.onClick cfg.swapFinish ] [ text "Fatto" ]
                                ]
                            ]


pauseOverlay : Config msg -> State -> Html msg
pauseOverlay cfg state =
    let
        chrome =
            state.chrome

        d =
            Ui.dialogSpec "pause-title"
    in
    div [ Attr.class "ov" ]
        [ div (Shared.dialogAttrs chrome.motion cfg.motionMsg d)
            [ Shared.dialogTitle d "Pausa"
            , Shared.afkModalBar chrome.afkLeft
            , p [] [ text "La pausa dura al massimo 10 secondi: poi si riparte." ]
            , Shared.speedSeg "Velocità della CPU" chrome.settings.speed cfg.setSpeed
            , div [ Attr.class "opt" ]
                [ span [] [ text "Autoplay" ]
                , div [ Attr.class "seg" ]
                    [ Shared.segBool False "Tocchi tu" (not chrome.settings.auto) (cfg.setAuto False)
                    , Shared.segBool True "Automatico" chrome.settings.auto (cfg.setAuto True)
                    ]
                ]
            , div [ Attr.class "row" ]
                [ button [ Attr.type_ "button", Attr.class "big", Events.onClick cfg.resume ] [ text "Riprendi" ]
                , button
                    [ Attr.type_ "button"
                    , Attr.class "ghost"
                    , Events.onClick cfg.quitOrLeave
                    ]
                    [ text "Esci dalla partita" ]
                ]
            ]
        ]
