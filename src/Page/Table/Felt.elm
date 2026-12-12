module Page.Table.Felt exposing
    ( Config
    , State
    , fromMatch
    , fromSnapshot
    , view
    )

{-| Deep Table felt chrome: one State projection + view for Local / Host / Guest.

Match and Snapshot project inside; adapters only supply chrome inputs + Config msgs.

-}

import Anim.Engine.Transition as Transition
import Domain.Match as Match exposing (Match, Prompt(..), RegStage(..))
import Html exposing (Html, b, button, div, header, li, main_, ol, p, small, span, text)
import Html.Attributes as Attr
import Html.Events as Events
import Local.Fx as Fx
import Local.Session as Session
import Local.Settings exposing (Settings, Speed)
import Local.Ui as Ui
import Online.Guest as Guest
import Online.Protocol as Protocol
import Page.Table.Shared as Shared



-- PUBLIC TYPES


{-| Projected felt chrome — adapters never build Html for seats / pile / act / overlays.
-}
type alias State =
    { timerText : String
    , timerLow : Bool
    , discardX : Int
    , seats : List SeatChip
    , me : Int
    , topCards : List CardFace
    , pileCount : Int
    , burned : Int
    , slapId : Maybe Int
    , claim : String
    , claimHot : Bool
    , log : List String
    , actEnabled : Bool
    , actTitle : String
    , actSubtitle : String
    , actCount : String
    , actShowAfk : Bool
    , afkLeft : Maybe Float
    , fxOverlay : Fx.Overlay
    , prompt : Maybe PromptChrome
    , pause : PauseChrome
    , netNote : Maybe String
    , swapSel : Maybe Int
    }


type alias Config msg =
    { onTap : msg
    , onPauseMenu : msg
    , onResume : msg
    , onDismissMenu : msg
    , onRequestPause : msg
    , onLeave : msg
    , onPickTarget : Int -> msg
    , onPlayDrawn : Int -> msg
    , onSwapToggle : Int -> msg
    , onSwapFinish : msg
    , setSpeed : Speed -> msg
    , setAuto : Bool -> msg
    , settings : Settings
    , motion : Transition.AnimState
    , motionMsg : Transition.AnimMsg -> msg
    , reducedMotion : Bool
    }



-- INTERNAL CHROME


type alias SeatChip =
    { name : String
    , countLabel : String
    , layers : Int
    , alive : Bool
    , human : Bool
    , isMe : Bool
    , turn : Bool
    , canTap : Bool
    , showAfk : Bool
    , takeHere : Bool
    , takeN : Int
    }


type alias CardFace =
    { id : Int
    , rank : String
    , suit : String
    , special : Bool
    }


type PromptChrome
    = ChromeRegPick
        { targetName : String
        , leftLabel : String
        , deckLen : Int
        , showAfk : Bool
        }
    | ChromeRegPlay
        { cards : List ( CardFace, String )
        , showAfk : Bool
        }
    | ChromeSwap
        { eligible : List { index : Int, name : String, count : Int }
        , showAfk : Bool
        }


type PauseChrome
    = NoPause
    | HostLocalPause
    | GuestPaused { message : String, canResume : Bool }
    | GuestMenu { autoplay : Maybe Bool }



-- FROM MATCH (Local / Host)


type alias MatchChrome =
    { match : Match
    , tLeft : Float
    , afkLeft : Maybe Float
    , slapId : Maybe Int
    , log : List String
    , paused : Bool
    , menuOpen : Bool
    , swapSel : Maybe Int
    , fxOverlay : Fx.Overlay
    , autoForSeat : Int -> Bool
    }


fromMatch : MatchChrome -> State
fromMatch chrome =
    let
        m =
            chrome.match

        seats =
            Match.seats m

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

        pile =
            Match.center m

        topCards =
            List.reverse (List.take 5 (List.reverse pile))
                |> List.map cardFromMatch

        afkSeat =
            afkSeatIndex chrome.afkLeft chrome.paused waiting m
    in
    { timerText =
        if Match.isTiming m || Match.timerExpired m then
            "0:00"

        else
            Session.formatTimer (floor chrome.tLeft)
    , timerLow = chrome.tLeft <= 30 && not (Match.timerExpired m)
    , discardX = Match.discardX m
    , seats =
        List.indexedMap
            (\i seat ->
                seatFromMatch m turn i seat afkSeat waiting chrome.fxOverlay
            )
            seats
    , me = me
    , topCards = topCards
    , pileCount = List.length pile
    , burned = Match.burned m
    , slapId = chrome.slapId
    , claim = claim
    , claimHot = claim /= ""
    , log = chrome.log
    , actEnabled = waiting && not chrome.paused
    , actTitle = matchActTitle m waiting
    , actSubtitle =
        if waiting then
            "Tocca per scartare"

        else if chrome.paused then
            "In pausa"

        else
            matchActSubtitle m
    , actCount =
        seats
            |> List.drop turn
            |> List.head
            |> Maybe.map (\s -> String.fromInt (List.length s.deck))
            |> Maybe.withDefault ""
    , actShowAfk = waiting && not chrome.paused
    , afkLeft = chrome.afkLeft
    , fxOverlay = chrome.fxOverlay
    , prompt = matchPrompt chrome
    , pause =
        if chrome.menuOpen then
            HostLocalPause

        else
            NoPause
    , netNote = Nothing
    , swapSel = chrome.swapSel
    }


seatFromMatch : Match -> Int -> Int -> Match.Seat -> Maybe Int -> Bool -> Fx.Overlay -> SeatChip
seatFromMatch m turn i seat afkSeat waiting fxOverlay =
    let
        alive =
            seat.alive

        layers =
            if alive && List.length seat.deck > 0 then
                min 12 (ceiling (toFloat (List.length seat.deck) / 4))

            else
                0

        canTap =
            waiting && i == turn && not seat.cpu

        ( takeHere, takeN ) =
            takeAt i fxOverlay
    in
    { name = seat.name
    , countLabel =
        if alive then
            String.fromInt (List.length seat.deck)

        else
            "fuori"
    , layers = layers
    , alive = alive
    , human = not seat.cpu
    , isMe = False
    , turn = alive && i == turn && not (Match.isOver m)
    , canTap = canTap
    , showAfk = afkSeat == Just i
    , takeHere = takeHere
    , takeN = takeN
    }


afkSeatIndex : Maybe Float -> Bool -> Bool -> Match -> Maybe Int
afkSeatIndex afkLeft paused waiting m =
    case afkLeft of
        Nothing ->
            Nothing

        Just _ ->
            if paused then
                Nothing

            else if waiting then
                Just (Match.nextSeat m)

            else
                Session.promptSeat m


matchActTitle : Match -> Bool -> String
matchActTitle m waiting =
    if Match.isOver m then
        "Partita finita"

    else if waiting then
        "Tocca a " ++ Session.seatName m (Match.nextSeat m)

    else
        case Match.mode m of
            Match.Timing ->
                "Scarto del timer"

            Match.Jacking ->
                "Scarti del Jack Rosso"

            Match.Playing ->
                "Turno di " ++ Session.seatName m (Match.nextSeat m)

            Match.Prompting _ ->
                "Turno di " ++ Session.seatName m (Match.nextSeat m)


matchActSubtitle : Match -> String
matchActSubtitle m =
    let
        i =
            Match.nextSeat m

        cpu =
            seatIsCpu m i
    in
    if Match.isPrompting m then
        "Si aspetta una scelta…"

    else if cpu then
        "Gioca la CPU…"

    else
        "Aspettiamo che scarti…"


seatIsCpu : Match -> Int -> Bool
seatIsCpu m i =
    Match.seats m
        |> List.drop i
        |> List.head
        |> Maybe.map .cpu
        |> Maybe.withDefault True


matchPrompt : MatchChrome -> Maybe PromptChrome
matchPrompt chrome =
    let
        m =
            chrome.match
    in
    case Match.mode m of
        Match.Prompting prompt ->
            let
                seat =
                    Maybe.withDefault -1 (Session.promptSeat m)

                human =
                    not (seatIsCpu m seat) && not (chrome.autoForSeat seat)
            in
            if not human || chrome.paused then
                Nothing

            else
                case prompt of
                    Regolamento r ->
                        case r.stage of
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
                                Just
                                    (ChromeRegPick
                                        { targetName = Session.seatName m t
                                        , leftLabel = " (" ++ String.fromInt r.left ++ " rimaste)"
                                        , deckLen = deckLen
                                        , showAfk = True
                                        }
                                    )

                            RegPlay ->
                                Just
                                    (ChromeRegPlay
                                        { cards =
                                            List.map
                                                (\drawn ->
                                                    ( cardFromMatch drawn.card
                                                    , Session.seatName m drawn.from
                                                    )
                                                )
                                                r.drawn
                                        , showAfk = True
                                        }
                                    )

                    Swap sp ->
                        Just
                            (ChromeSwap
                                { eligible =
                                    List.map
                                        (\j ->
                                            { index = j
                                            , name = Session.seatName m j
                                            , count =
                                                Match.seats m
                                                    |> List.drop j
                                                    |> List.head
                                                    |> Maybe.map (\s -> List.length s.deck)
                                                    |> Maybe.withDefault 0
                                            }
                                        )
                                        sp.eligible
                                , showAfk = True
                                }
                            )

        _ ->
            Nothing


cardFromMatch : Match.Card -> CardFace
cardFromMatch c =
    { id = c.id, rank = c.rank, suit = c.suit, special = c.special }



-- FROM SNAPSHOT (Guest)


type alias SnapshotChrome =
    { snap : Protocol.Snapshot
    , meId : String
    , displayTl : Float
    , slapId : Maybe Int
    , menuOpen : Bool
    , swapSel : Maybe Int
    , fxOverlay : Fx.Overlay
    , netNote : String
    }


fromSnapshot : SnapshotChrome -> State
fromSnapshot chrome =
    let
        snap =
            chrome.snap

        meId =
            chrome.meId

        n =
            List.length snap.pl

        me =
            Guest.mySeat meId snap |> Maybe.withDefault 0

        myWait =
            snap.w >= 0 && Guest.mine meId snap.w snap
    in
    { timerText =
        if snap.ph == "timer" || snap.te then
            "0:00"

        else
            Session.formatTimer (floor chrome.displayTl)
    , timerLow = chrome.displayTl <= 30 && not snap.ov
    , discardX = snap.x
    , seats =
        List.indexedMap
            (\i seat -> seatFromSnapshot snap n me meId i seat chrome.fxOverlay)
            snap.pl
    , me = me
    , topCards = List.map cardFromArr snap.top
    , pileCount = snap.cn
    , burned = snap.bu
    , slapId = chrome.slapId
    , claim = snap.cl
    , claimHot = snap.hot
    , log = snap.lg
    , actEnabled = myWait && not snap.pa && not chrome.menuOpen
    , actTitle = guestActTitle snap myWait
    , actSubtitle = guestActSubtitle snap myWait
    , actCount =
        case
            List.drop
                (if myWait then
                    snap.w

                 else
                    snap.tu
                )
                snap.pl
                |> List.head
        of
            Just p ->
                if p.c >= 0 then
                    String.fromInt p.c

                else
                    ""

            Nothing ->
                ""
    , actShowAfk = False
    , afkLeft = Nothing
    , fxOverlay = chrome.fxOverlay
    , prompt = guestPrompt chrome
    , pause = guestPause chrome
    , netNote = Just chrome.netNote
    , swapSel = chrome.swapSel
    }


seatFromSnapshot : Protocol.Snapshot -> Int -> Int -> String -> Int -> Protocol.SeatView -> Fx.Overlay -> SeatChip
seatFromSnapshot snap _ _ meId i seat fxOverlay =
    let
        alive =
            seat.c >= 0

        layers =
            if alive && seat.c > 0 then
                min 12 (ceiling (toFloat seat.c / 4))

            else
                0

        canTap =
            snap.w == i && Guest.mine meId i snap && not snap.pa

        ( takeHere, takeN ) =
            takeAt i fxOverlay
    in
    { name = seat.n
    , countLabel =
        if alive then
            String.fromInt seat.c

        else
            "fuori"
    , layers = layers
    , alive = alive
    , human = not seat.cpu
    , isMe = Guest.mine meId i snap
    , turn = alive && i == snap.tu && not snap.ov
    , canTap = canTap
    , showAfk = False
    , takeHere = takeHere
    , takeN = takeN
    }


takeAt : Int -> Fx.Overlay -> ( Bool, Int )
takeAt i fxOverlay =
    case fxOverlay.take of
        Just t ->
            ( t.owner == i, t.n )

        Nothing ->
            ( False, 0 )


guestActTitle : Protocol.Snapshot -> Bool -> String
guestActTitle snap myWait =
    if myWait then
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


guestActSubtitle : Protocol.Snapshot -> Bool -> String
guestActSubtitle snap myWait =
    if myWait then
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


guestPrompt : SnapshotChrome -> Maybe PromptChrome
guestPrompt chrome =
    let
        snap =
            chrome.snap

        meId =
            chrome.meId
    in
    case snap.pr of
        Nothing ->
            Nothing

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
                Nothing

            else
                case pr of
                    Protocol.PromptReg r ->
                        if r.stage == "pick" then
                            Just
                                (ChromeRegPick
                                    { targetName = Maybe.withDefault "?" r.tn
                                    , leftLabel =
                                        case r.left of
                                            Just left ->
                                                " (" ++ String.fromInt left ++ " rimaste)"

                                            Nothing ->
                                                ""
                                    , deckLen = Maybe.withDefault 0 r.tc
                                    , showAfk = False
                                    }
                                )

                        else
                            Just
                                (ChromeRegPlay
                                    { cards =
                                        List.map
                                            (\( card, from ) ->
                                                ( cardFromArr card, from )
                                            )
                                            r.cards
                                    , showAfk = False
                                    }
                                )

                    Protocol.PromptSwap sp ->
                        Just
                            (ChromeSwap
                                { eligible =
                                    List.map
                                        (\j ->
                                            { index = j
                                            , name =
                                                List.drop j snap.pl
                                                    |> List.head
                                                    |> Maybe.map .n
                                                    |> Maybe.withDefault "?"
                                            , count =
                                                List.drop j snap.pl
                                                    |> List.head
                                                    |> Maybe.map .c
                                                    |> Maybe.withDefault 0
                                            }
                                        )
                                        sp.el
                                , showAfk = False
                                }
                            )


guestPause : SnapshotChrome -> PauseChrome
guestPause chrome =
    let
        snap =
            chrome.snap

        meId =
            chrome.meId
    in
    if chrome.menuOpen then
        let
            my =
                Guest.mySeat meId snap

            au =
                case my of
                    Just i ->
                        List.drop i snap.pl |> List.head |> Maybe.map .au |> Maybe.withDefault False

                    Nothing ->
                        False
        in
        GuestMenu
            { autoplay =
                case my of
                    Just _ ->
                        Just au

                    Nothing ->
                        Nothing
            }

    else if snap.pa then
        GuestPaused
            { message =
                if String.isEmpty snap.pz then
                    "Partita in pausa. Si riparte da sola entro 10 secondi."

                else
                    snap.pz ++ " ha messo in pausa. Si riparte da sola entro 10 secondi."
            , canResume = snap.pi >= 0 && Guest.mine meId snap.pi snap
            }

    else
        NoPause


cardFromArr : Protocol.CardArr -> CardFace
cardFromArr c =
    { id = c.id, rank = c.r, suit = c.suit, special = c.sp }



-- VIEW


view : Config msg -> State -> Html msg
view cfg state =
    let
        n =
            List.length state.seats

        fxChrome =
            { fxOverlay = state.fxOverlay
            , motion = cfg.motion
            , reducedMotion = cfg.reducedMotion
            , settingsTk = cfg.settings.tk
            }
    in
    main_ [ Attr.id "game", Attr.class "shell game" ]
        [ header [ Attr.class "top" ]
            [ div [ Attr.class "tbox" ]
                [ span
                    [ Attr.id "tm"
                    , Attr.classList [ ( "low", state.timerLow ) ]
                    ]
                    [ text state.timerText ]
                , small [ Attr.id "tx" ]
                    [ text (String.fromInt state.discardX ++ " da scartare") ]
                ]
            , button
                [ Attr.type_ "button"
                , Attr.id "pause"
                , Attr.class "ic"
                , Attr.attribute "aria-label" "Pausa e menu"
                , Events.onClick cfg.onPauseMenu
                ]
                [ text "II" ]
            ]
        , div [ Attr.id "felt", Attr.class "felt" ]
            (List.indexedMap (viewSeatChip cfg n state.me state.afkLeft) state.seats
                ++ [ viewMid state ]
                ++ takeFlyNodes fxChrome n state.me
            )
        , div
            [ Attr.id "claim"
            , Attr.classList [ ( "claim", True ), ( "hot", state.claimHot ) ]
            ]
            [ text state.claim ]
        , ol [ Attr.id "log", Attr.class "log" ]
            (List.map (\line -> li [] [ text line ]) state.log)
        , viewAct cfg state
        , case state.netNote of
            Just note ->
                p [ Attr.id "net", Attr.class "note" ] [ text note ]

            Nothing ->
                text ""
        , Shared.fxOverlays fxChrome cfg.motionMsg
        , viewPrompt cfg state
        , viewPause cfg state
        ]


viewMid : State -> Html msg
viewMid state =
    div [ Attr.class "mid" ]
        [ div [ Attr.id "pile", Attr.class "pile" ]
            (if List.isEmpty state.topCards then
                [ div [ Attr.class "empty" ] [ text "mazzo\nvuoto" ] ]

             else
                List.indexedMap (\i c -> viewCard state.slapId c i) state.topCards
            )
        , div [ Attr.id "cnt", Attr.class "cnt" ]
            [ text
                (String.fromInt state.pileCount
                    ++ (if state.pileCount == 1 then
                            " carta al centro"

                        else
                            " carte al centro"
                       )
                    ++ (if state.burned > 0 then
                            " · " ++ String.fromInt state.burned ++ " bruciate"

                        else
                            ""
                       )
                )
            ]
        ]


viewAct : Config msg -> State -> Html msg
viewAct cfg state =
    button
        [ Attr.type_ "button"
        , Attr.id "act"
        , Attr.class "act"
        , Attr.disabled (not state.actEnabled)
        , Events.onClick cfg.onTap
        ]
        [ span [ Attr.class "back" ] []
        , span [ Attr.class "al" ]
            [ b [ Attr.id "aw" ] [ text state.actTitle ]
            , small [ Attr.id "as" ] [ text state.actSubtitle ]
            ]
        , span [ Attr.id "ac", Attr.class "acn" ] [ text state.actCount ]
        , span [ Attr.id "acb" ]
            [ if state.actShowAfk then
                Shared.afkCountdownBar state.afkLeft

              else
                text ""
            ]
        ]


viewSeatChip : Config msg -> Int -> Int -> Maybe Float -> Int -> SeatChip -> Html msg
viewSeatChip cfg n me afkLeft i seat =
    let
        pos =
            Fx.seatPct n me i
    in
    div
        ([ Attr.classList
            [ ( "seat", True )
            , ( "hum", seat.human )
            , ( "me", seat.isMe )
            , ( "turn", seat.turn )
            , ( "out", not seat.alive )
            , ( "mine", seat.canTap )
            , ( "got", seat.takeHere )
            ]
         , Attr.attribute "data-seat" (String.fromInt i)
         , Attr.style "left" (String.fromFloat pos.x ++ "%")
         , Attr.style "top" (String.fromFloat pos.y ++ "%")
         ]
            ++ (if seat.canTap then
                    [ Events.onClick cfg.onTap ]

                else
                    []
               )
        )
        [ div
            [ Attr.classList
                [ ( "dk", True )
                , ( "none", seat.layers == 0 )
                ]
            ]
            (List.range 0 (seat.layers - 1)
                |> List.map (\k -> Html.node "i" [ Attr.style "--k" (String.fromInt k) ] [])
            )
        , if seat.takeHere then
            span [ Attr.class "fl" ] [ text ("+" ++ String.fromInt seat.takeN) ]

          else
            text ""
        , div [ Attr.class "np" ]
            [ span [ Attr.class "nm" ] [ text seat.name ]
            , span [ Attr.class "ct" ] [ text seat.countLabel ]
            , span [ Attr.class "cdw" ]
                [ if seat.showAfk then
                    Shared.afkCountdownBar afkLeft

                  else
                    text ""
                ]
            ]
        ]


viewPrompt : Config msg -> State -> Html msg
viewPrompt cfg state =
    case state.prompt of
        Nothing ->
            text ""

        Just (ChromeRegPick spec) ->
            let
                d =
                    Ui.dialogSpec "prompt-rg-title"
            in
            div [ Attr.class "ov" ]
                [ div (Shared.dialogAttrs cfg.motion cfg.motionMsg d)
                    [ Shared.dialogTitle d "Carta Regolamento"
                    , if spec.showAfk then
                        Shared.afkModalBar state.afkLeft

                      else
                        text ""
                    , div []
                        [ p []
                            [ text ("Pesca da " ++ spec.targetName ++ spec.leftLabel) ]
                        , div [ Attr.class "backs" ]
                            (List.range 0 (spec.deckLen - 1)
                                |> List.map
                                    (\idx ->
                                        button
                                            [ Attr.type_ "button"
                                            , Attr.class "bk"
                                            , Attr.attribute "aria-label" (Ui.regBackLabel idx)
                                            , Events.onClick (cfg.onPickTarget idx)
                                            ]
                                            [ small [] [ text (String.fromInt (idx + 1)) ] ]
                                    )
                            )
                        ]
                    ]
                ]

        Just (ChromeRegPlay spec) ->
            let
                d =
                    Ui.dialogSpec "prompt-rg-title"
            in
            div [ Attr.class "ov" ]
                [ div (Shared.dialogAttrs cfg.motion cfg.motionMsg d)
                    [ Shared.dialogTitle d "Carta Regolamento"
                    , if spec.showAfk then
                        Shared.afkModalBar state.afkLeft

                      else
                        text ""
                    , div []
                        [ p [] [ text "Scegli quale carta giocare" ]
                        , div [ Attr.class "pick" ]
                            (List.indexedMap
                                (\idx ( card, from ) ->
                                    button
                                        [ Attr.type_ "button"
                                        , Attr.class "pk"
                                        , Attr.attribute "aria-label" ("Gioca carta da " ++ from)
                                        , Events.onClick (cfg.onPlayDrawn idx)
                                        ]
                                        [ viewCard Nothing card 0
                                        , small [] [ text from ]
                                        ]
                                )
                                spec.cards
                            )
                        ]
                    ]
                ]

        Just (ChromeSwap spec) ->
            let
                d =
                    Ui.dialogSpec "prompt-swap-title"
            in
            div [ Attr.class "ov" ]
                [ div (Shared.dialogAttrs cfg.motion cfg.motionMsg d)
                    [ Shared.dialogTitle d "Jack Rosso"
                    , if spec.showAfk then
                        Shared.afkModalBar state.afkLeft

                      else
                        text ""
                    , p [] [ text "Tocca due mazzi per scambiarli, poi Fatto." ]
                    , div [ Attr.class "sw" ]
                        (List.map
                            (\j ->
                                let
                                    selected =
                                        state.swapSel == Just j.index
                                in
                                button
                                    [ Attr.type_ "button"
                                    , Attr.classList [ ( "swb", True ), ( "sel", selected ) ]
                                    , Attr.attribute "aria-label" (Ui.swapDeckLabel j.name)
                                    , Attr.attribute "aria-pressed"
                                        (if selected then
                                            "true"

                                         else
                                            "false"
                                        )
                                    , Events.onClick (cfg.onSwapToggle j.index)
                                    ]
                                    [ span [] [ text j.name ]
                                    , b [] [ text (String.fromInt j.count) ]
                                    ]
                            )
                            spec.eligible
                        )
                    , button
                        [ Attr.type_ "button"
                        , Attr.class "big"
                        , Events.onClick cfg.onSwapFinish
                        ]
                        [ text "Fatto" ]
                    ]
                ]


viewPause : Config msg -> State -> Html msg
viewPause cfg state =
    case state.pause of
        NoPause ->
            text ""

        HostLocalPause ->
            let
                d =
                    Ui.dialogSpec "pause-title"
            in
            div [ Attr.class "ov" ]
                [ div (Shared.dialogAttrs cfg.motion cfg.motionMsg d)
                    [ Shared.dialogTitle d "Pausa"
                    , Shared.afkModalBar state.afkLeft
                    , p [] [ text "La pausa dura al massimo 10 secondi: poi si riparte." ]
                    , Shared.speedSeg "Velocità della CPU" cfg.settings.speed cfg.setSpeed
                    , div [ Attr.class "opt" ]
                        [ span [] [ text "Autoplay" ]
                        , div [ Attr.class "seg" ]
                            [ Shared.segBool False "Tocchi tu" (not cfg.settings.auto) (cfg.setAuto False)
                            , Shared.segBool True "Automatico" cfg.settings.auto (cfg.setAuto True)
                            ]
                        ]
                    , div [ Attr.class "row" ]
                        [ button
                            [ Attr.type_ "button"
                            , Attr.class "big"
                            , Events.onClick cfg.onResume
                            ]
                            [ text "Riprendi" ]
                        , button
                            [ Attr.type_ "button"
                            , Attr.class "ghost"
                            , Events.onClick cfg.onLeave
                            ]
                            [ text "Esci dalla partita" ]
                        ]
                    ]
                ]

        GuestPaused g ->
            let
                d =
                    Ui.dialogSpec "pause-title"
            in
            div [ Attr.class "ov" ]
                [ div (Shared.dialogAttrs cfg.motion cfg.motionMsg d)
                    [ Shared.dialogTitle d "Pausa"
                    , p [] [ text g.message ]
                    , if g.canResume then
                        button
                            [ Attr.type_ "button"
                            , Attr.class "big"
                            , Events.onClick cfg.onResume
                            ]
                            [ text "Riprendi" ]

                      else
                        text ""
                    ]
                ]

        GuestMenu g ->
            let
                d =
                    Ui.dialogSpec "pause-title"
            in
            div [ Attr.class "ov" ]
                [ div (Shared.dialogAttrs cfg.motion cfg.motionMsg d)
                    [ Shared.dialogTitle d "Menu"
                    , case g.autoplay of
                        Just au ->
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
                        ((case g.autoplay of
                            Just _ ->
                                [ button
                                    [ Attr.type_ "button"
                                    , Attr.class "big alt"
                                    , Events.onClick cfg.onRequestPause
                                    ]
                                    [ text "Pausa" ]
                                ]

                            Nothing ->
                                []
                         )
                            ++ [ button
                                    [ Attr.type_ "button"
                                    , Attr.class "big"
                                    , Events.onClick cfg.onDismissMenu
                                    ]
                                    [ text "Resta" ]
                               , button
                                    [ Attr.type_ "button"
                                    , Attr.class "ghost"
                                    , Events.onClick cfg.onLeave
                                    ]
                                    [ text "Esci dal tavolo" ]
                               ]
                        )
                    ]
                ]



-- CARDS / FLY (felt-local; was Shared)


type alias FxChrome =
    { fxOverlay : Fx.Overlay
    , motion : Transition.AnimState
    , reducedMotion : Bool
    , settingsTk : Speed
    }


takeFlyNodes : FxChrome -> Int -> Int -> List (Html msg)
takeFlyNodes chrome n me =
    case chrome.fxOverlay.take of
        Nothing ->
            []

        Just t ->
            if not (Fx.takeFlyEnabled chrome.reducedMotion) then
                []

            else
                let
                    target =
                        Fx.seatPct n me t.owner

                    flyMs =
                        (Fx.tkMs chrome.settingsTk).fly

                    count =
                        min 8 (max 1 t.n)
                in
                List.range 0 (count - 1)
                    |> List.map
                        (\k ->
                            div
                                [ Attr.class "fly"
                                , Attr.style "--tx" (String.fromFloat target.x ++ "%")
                                , Attr.style "--ty" (String.fromFloat target.y ++ "%")
                                , Attr.style "--fly" (String.fromInt flyMs ++ "ms")
                                , Attr.style "--d"
                                    (String.fromInt
                                        (round (toFloat (count - 1 - k) * toFloat flyMs * 0.1))
                                        ++ "ms"
                                    )
                                , Attr.style "--rot" (String.fromInt (18 + k * 6) ++ "deg")
                                ]
                                [ div [ Attr.class "dk" ]
                                    [ Html.node "i" [ Attr.style "--k" "0" ] [] ]
                                ]
                        )


viewCard : Maybe Int -> CardFace -> Int -> Html msg
viewCard slapId c i =
    let
        red =
            c.suit == "♥" || c.suit == "♦"

        slap =
            slapId == Just c.id

        cls =
            String.join " "
                [ "card"
                , "slot"
                , if c.rank == "JK" then
                    "jk"

                  else if c.rank == "RG" then
                    "rg"

                  else if red then
                    "red"

                  else
                    ""
                , if c.special then
                    "sp"

                  else
                    ""
                , if slap then
                    "in"

                  else
                    ""
                ]

        label =
            if c.rank == "JK" then
                "JOLLY"

            else if c.rank == "RG" then
                "§"

            else
                c.rank ++ c.suit
    in
    div
        [ Attr.class cls
        , Attr.style "--o" (String.fromInt i)
        , Attr.style "--r" (String.fromInt (modBy 11 (i * 3) - 5) ++ "deg")
        ]
        [ text label ]
