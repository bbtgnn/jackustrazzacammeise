module Page.Table.Guest exposing
    ( ApplyOut(..)
    , Config
    , Effect(..)
    , Model
    , Msg(..)
    , Session
    , ViewConfig
    , apply
    , effectsToCmd
    , emptyModel
    , sessionOf
    , snapshot
    , step
    , subscriptions
    , update
    , view
    , withSession
    , withSnapshot
    )

{-| Guest Table page TEA: Snapshot + guest chrome + session.
Pure loop is `apply`/`step` + Effect; `update` maps EmitAct/Media → Cmd.
-}

import Anim.Engine.Transition as Transition
import Browser.Dom as Dom
import Browser.Events
import Html exposing (Html, b, button, div, header, li, main_, ol, p, small, span, text)
import Html as Html
import Html.Attributes as Attr
import Html.Events as Events
import Json.Encode as Encode
import Local.Fx as Fx
import Local.Session as Session
import Local.Settings exposing (Settings, Speed(..))
import Local.Ui as Ui
import Online.Connection as Conn exposing (Connection, Role(..))
import Online.Guest as Guest
import Online.Protocol as Protocol
import Page.Table.Shared as Shared
import Ports
import Process
import Task


type alias Session =
    { connection : Connection
    , onlineCode : String
    , onlineStatus : String
    , hostRetries : Int
    , remoteHostId : Maybe String
    , hostGoneArmed : Bool
    , hostGoneCheck : Int
    }


type alias Model =
    { guest : Guest.GuestState
    , fxOverlay : Fx.Overlay
    , fxGen : Int
    , slapId : Maybe Int
    , winnerName : Maybe String
    , paused : Bool
    , menuOpen : Bool
    , swapSel : Maybe Int
    , log : List String
    , tLeft : Float
    , connection : Connection
    , onlineCode : String
    , onlineStatus : String
    , hostRetries : Int
    , remoteHostId : Maybe String
    , hostGoneArmed : Bool
    , hostGoneCheck : Int
    }


type alias Config =
    { settings : Settings
    , me : Maybe String
    }


type alias ViewConfig msg =
    { toMsg : Msg -> msg
    , setAuto : Bool -> msg
    , leaveTable : msg
    , guestRequestPause : msg
    , motionMsg : Transition.AnimMsg -> msg
    , settings : Settings
    , motion : Transition.AnimState
    , reducedMotion : Bool
    }


type Msg
    = Clock Float
    | HumanTap
    | ClearFx Int
    | Apply Protocol.Snapshot
    | PauseMenu
    | Resume
    | DismissMenu
    | SwapToggle Int
    | SwapFinish
    | PickTarget Int
    | PlayDrawnCard Int
    | FocusNoOp
    | PublishPresence Float
    | GuestHiAfterPresence
    | HostGoneCheck Int


type Effect
    = Media (List Encode.Value)
    | SleepClearFx Int Int
    | EmitAct Protocol.Action
    | Focus String


type ApplyOut
    = Applied Model (List Effect)
    | Closed
    | Ignored
    | Invalid


idleSession : Session
idleSession =
    { connection = Conn.idle
    , onlineCode = ""
    , onlineStatus = ""
    , hostRetries = 0
    , remoteHostId = Nothing
    , hostGoneArmed = False
    , hostGoneCheck = 0
    }


emptyModel : Model
emptyModel =
    withSession idleSession
        { guest = Guest.init
        , fxOverlay = Fx.emptyOverlay
        , fxGen = 0
        , slapId = Nothing
        , winnerName = Nothing
        , paused = False
        , menuOpen = False
        , swapSel = Nothing
        , log = []
        , tLeft = 0
        , connection = Conn.idle
        , onlineCode = ""
        , onlineStatus = ""
        , hostRetries = 0
        , remoteHostId = Nothing
        , hostGoneArmed = False
        , hostGoneCheck = 0
        }


withSession : Session -> Model -> Model
withSession s model =
    { model
        | connection = s.connection
        , onlineCode = s.onlineCode
        , onlineStatus = s.onlineStatus
        , hostRetries = s.hostRetries
        , remoteHostId = s.remoteHostId
        , hostGoneArmed = s.hostGoneArmed
        , hostGoneCheck = s.hostGoneCheck
    }


withSnapshot : Protocol.Snapshot -> Model
withSnapshot snap =
    { emptyModel
        | guest =
            { ep = snap.e
            , seq = snap.s
            , snap = Just snap
            , displayTl = snap.tl
            }
        , tLeft = snap.tl
        , paused = snap.pa
        , log = snap.lg
    }


snapshot : Model -> Maybe Protocol.Snapshot
snapshot model =
    model.guest.snap


sessionOf : Model -> Session
sessionOf model =
    { connection = model.connection
    , onlineCode = model.onlineCode
    , onlineStatus = model.onlineStatus
    , hostRetries = model.hostRetries
    , remoteHostId = model.remoteHostId
    , hostGoneArmed = model.hostGoneArmed
    , hostGoneCheck = model.hostGoneCheck
    }



-- APPLY


apply : Protocol.Snapshot -> Config -> Model -> ApplyOut
apply snap cfg model =
    case Guest.applySt snap model.guest of
        Guest.Closed ->
            Closed

        Guest.Ignored ->
            Ignored

        Guest.Invalid ->
            Invalid

        Guest.Accepted g1 ->
            let
                ( model1, effects ) =
                    foldAccepted snap cfg { model | guest = g1 }
            in
            Applied model1 effects



-- UPDATE


step : Msg -> Config -> Model -> ( Model, List Effect )
step msg cfg model =
    case msg of
        Apply snap ->
            case apply snap cfg model of
                Applied model1 effects ->
                    ( model1, effects )

                Closed ->
                    ( model, [] )

                Ignored ->
                    ( model, [] )

                Invalid ->
                    ( model, [] )

        Clock dtMs ->
            let
                g1 =
                    Guest.tickDisplayTl (dtMs / 1000) model.guest
            in
            ( { model | guest = g1, tLeft = g1.displayTl }, [] )

        HumanTap ->
            humanTap cfg model

        ClearFx gen ->
            if gen /= model.fxGen then
                ( model, [] )

            else
                ( { model | fxOverlay = Fx.emptyOverlay }, [] )

        PauseMenu ->
            if model.guest.snap == Nothing then
                ( model, [] )

            else
                ( { model | menuOpen = True }
                , [ Focus (Ui.dialogSpec "pause-title").focusId ]
                )

        Resume ->
            ( { model | menuOpen = False }, [ EmitAct Protocol.Resume ] )

        DismissMenu ->
            ( { model | menuOpen = False }, [] )

        SwapToggle j ->
            case model.swapSel of
                Nothing ->
                    ( { model | swapSel = Just j }, [] )

                Just a ->
                    if a == j then
                        ( { model | swapSel = Nothing }, [] )

                    else
                        ( { model | swapSel = Nothing }, [ EmitAct (Protocol.Swap a j) ] )

        SwapFinish ->
            ( { model | swapSel = Nothing }, [ EmitAct Protocol.Done ] )

        PickTarget idx ->
            ( model, [ EmitAct (Protocol.Pick idx) ] )

        PlayDrawnCard idx ->
            ( model, [ EmitAct (Protocol.Reg idx) ] )

        FocusNoOp ->
            ( model, [] )

        PublishPresence _ ->
            ( model, [] )

        GuestHiAfterPresence ->
            ( model, [] )

        HostGoneCheck _ ->
            ( model, [] )


update : Msg -> Config -> Model -> ( Model, Cmd Msg )
update msg cfg model =
    case msg of
        PublishPresence t ->
            ( model
            , Cmd.batch
                [ Ports.peerCmd
                    (Conn.encodePresence (Conn.trimDisplayName cfg.settings.oname) Conn.Guest t)
                , Task.succeed () |> Task.perform (\_ -> GuestHiAfterPresence)
                ]
            )

        GuestHiAfterPresence ->
            ( model, Ports.peerCmd (Guest.encodeEmitAct Protocol.Hi) )

        HostGoneCheck token ->
            if token /= model.hostGoneCheck || not model.hostGoneArmed then
                ( model, Cmd.none )

            else if Conn.hostPresent (Conn.peers model.connection) then
                ( { model | hostGoneArmed = False }, Cmd.none )

            else
                ( model, Cmd.none )

        _ ->
            let
                ( model1, effects ) =
                    step msg cfg model
            in
            ( model1, effectsToCmd effects )


effectsToCmd : List Effect -> Cmd Msg
effectsToCmd effects =
    effects
        |> List.map
            (\e ->
                case e of
                    Media vals ->
                        vals
                            |> List.map Ports.mediaCmd
                            |> Cmd.batch

                    SleepClearFx gen ms ->
                        Process.sleep (toFloat ms)
                            |> Task.perform (\_ -> ClearFx gen)

                    EmitAct act ->
                        Ports.peerCmd (Guest.encodeEmitAct act)

                    Focus id ->
                        Task.attempt (\_ -> FocusNoOp) (Dom.focus id)
            )
        |> Cmd.batch


subscriptions : Model -> Sub Msg
subscriptions model =
    if model.paused || model.guest.snap /= Nothing then
        Browser.Events.onAnimationFrameDelta Clock

    else
        Sub.none


humanTap : Config -> Model -> ( Model, List Effect )
humanTap cfg model =
    case ( model.guest.snap, cfg.me ) of
        ( Just snap, Just meId ) ->
            if model.menuOpen || snap.ov || snap.pa || snap.w < 0 || not (Guest.mine meId snap.w snap) then
                ( model, [] )

            else
                ( model, [ EmitAct (Protocol.Tap snap.s) ] )

        _ ->
            ( model, [] )


foldAccepted : Protocol.Snapshot -> Config -> Model -> ( Model, List Effect )
foldAccepted snap cfg model =
    let
        localFx =
            fxFromProtocol snap.fx

        gated =
            Fx.gateSound cfg.settings.sound localFx

        overlay =
            Fx.overlayFrom localFx

        gen =
            if hasOverlayVisual overlay then
                model.fxGen + 1

            else
                model.fxGen

        clearMs =
            overlayClearMs cfg.settings.tk overlay

        nextOverlay =
            mergeFxOverlay overlay model.fxOverlay

        media =
            Fx.mediaCmds gated

        mediaEffects =
            if List.isEmpty media then
                []

            else
                [ Media media ]

        clearEffects =
            if hasOverlayVisual overlay then
                [ SleepClearFx gen clearMs ]

            else
                []

        winnerName =
            case snap.go of
                Just go ->
                    Just go.w

                Nothing ->
                    model.winnerName

        slapId =
            snap.top
                |> List.reverse
                |> List.head
                |> Maybe.map .id

        model1 =
            { model
                | paused = snap.pa
                , menuOpen =
                    if snap.pa then
                        False

                    else
                        model.menuOpen
                , swapSel =
                    if snap.pr == Nothing then
                        Nothing

                    else
                        model.swapSel
                , winnerName = winnerName
                , log = snap.lg
                , tLeft = snap.tl
                , fxOverlay = nextOverlay
                , fxGen = gen
                , slapId = slapId
            }
    in
    ( model1, mediaEffects ++ clearEffects )



-- HELPERS


fxFromProtocol : List Protocol.FxEvent -> List Fx.Fx
fxFromProtocol =
    List.filterMap
        (\fx ->
            case fx of
                Protocol.Sfx k ->
                    Just (Fx.Sfx k)

                Protocol.Buzz ms ->
                    Just (Fx.Buzz (Fx.BuzzMs ms))

                Protocol.Toast b s ->
                    Just (Fx.Toast { big = b, sub = s })

                Protocol.Shout w ->
                    Just (Fx.Shout w)

                Protocol.Take o n big ->
                    Just (Fx.Take { owner = o, n = n, big = big })

                Protocol.UnknownFx _ ->
                    Nothing
        )


hasOverlayVisual : Fx.Overlay -> Bool
hasOverlayVisual o =
    o.toast /= Nothing || o.shout /= Nothing || o.take /= Nothing || o.jackpot /= Nothing


mergeFxOverlay : Fx.Overlay -> Fx.Overlay -> Fx.Overlay
mergeFxOverlay incoming current =
    if not (hasOverlayVisual incoming) then
        current

    else
        { toast =
            case incoming.toast of
                Just t ->
                    Just t

                Nothing ->
                    current.toast
        , shout =
            case incoming.shout of
                Just w ->
                    Just w

                Nothing ->
                    current.shout
        , take =
            case incoming.take of
                Just t ->
                    Just t

                Nothing ->
                    current.take
        , jackpot =
            case incoming.jackpot of
                Just lv ->
                    Just lv

                Nothing ->
                    current.jackpot
        }


overlayClearMs : Speed -> Fx.Overlay -> Int
overlayClearMs tk overlay =
    let
        showMs =
            max (Fx.tkMs tk).show
                (if overlay.shout /= Nothing then
                    1350

                 else
                    0
                )

        takeMs =
            case overlay.take of
                Just t ->
                    Fx.scheduleHold tk [ Fx.Take t ]

                Nothing ->
                    0

        jackpotMs =
            if overlay.jackpot /= Nothing then
                2100

            else
                0
    in
    max showMs (max takeMs jackpotMs)


-- VIEW


view : ViewConfig msg -> Model -> Html msg
view cfg model =
    case model.guest.snap of
        Nothing ->
            text ""

        Just snap ->
            viewSnap cfg model snap


viewSnap : ViewConfig msg -> Model -> Protocol.Snapshot -> Html msg
viewSnap cfg model snap =
    let
        meId =
            Maybe.withDefault "" (Conn.me model.connection)

        n =
            List.length snap.pl

        me =
            Guest.mySeat meId snap |> Maybe.withDefault 0

        myWait =
            snap.w >= 0 && Guest.mine meId snap.w snap

        displayTl =
            model.guest.displayTl

        codeLabel =
            Maybe.withDefault model.onlineCode (Conn.code model.connection)
                |> String.toUpper

        peersN =
            List.length (Conn.peers model.connection)

        fxChrome =
            { fxOverlay = model.fxOverlay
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
            , button [ Attr.type_ "button", Attr.id "pause", Attr.class "ic", Attr.attribute "aria-label" "Pausa e menu", Events.onClick (cfg.toMsg PauseMenu) ] [ text "II" ]
            ]
        , div [ Attr.id "felt", Attr.class "felt" ]
            (List.indexedMap (guestSeatChip cfg model snap n me meId) snap.pl
                ++ [ div [ Attr.class "mid" ]
                        [ div [ Attr.id "pile", Attr.class "pile" ]
                            (if List.isEmpty snap.top then
                                [ div [ Attr.class "empty" ] [ text "mazzo\nvuoto" ] ]

                             else
                                List.indexedMap (\i c -> Shared.viewCardArr model.slapId c i) snap.top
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
            , Attr.disabled (not myWait || snap.pa || model.menuOpen)
            , Events.onClick (cfg.toMsg HumanTap)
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
        , guestPromptOverlay cfg model snap meId
        , if snap.pa && not model.menuOpen then
            guestPauseOverlay cfg model snap meId

          else
            text ""
        , if model.menuOpen then
            guestMenuOverlay cfg model snap meId

          else
            text ""
        ]


guestSeatChip : ViewConfig msg -> Model -> Protocol.Snapshot -> Int -> Int -> String -> Int -> Protocol.SeatView -> Html msg
guestSeatChip cfg model snap n me meId i seat =
    let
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
            case model.fxOverlay.take of
                Just t ->
                    t.owner == i

                Nothing ->
                    False

        takeN =
            case model.fxOverlay.take of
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
                    [ Events.onClick (cfg.toMsg HumanTap) ]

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


guestPromptOverlay : ViewConfig msg -> Model -> Protocol.Snapshot -> String -> Html msg
guestPromptOverlay cfg model snap meId =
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
            if not (Guest.mine meId seat snap) || snap.pa || model.menuOpen then
                text ""

            else
                case pr of
                    Protocol.PromptReg r ->
                        let
                            d =
                                Ui.dialogSpec "prompt-rg-title"
                        in
                        div [ Attr.class "ov" ]
                            [ div (Shared.dialogAttrs cfg.motion cfg.motionMsg d)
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
                                                                , Events.onClick (cfg.toMsg (PickTarget idx))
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
                                                            , Events.onClick (cfg.toMsg (PlayDrawnCard idx))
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
                            [ div (Shared.dialogAttrs cfg.motion cfg.motionMsg d)
                                [ Shared.dialogTitle d "Jack Rosso"
                                , p [] [ text "Tocca due mazzi per scambiarli, poi Fatto." ]
                                , div [ Attr.class "sw" ]
                                    (List.map
                                        (\j ->
                                            let
                                                selected =
                                                    model.swapSel == Just j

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
                                                , Events.onClick (cfg.toMsg (SwapToggle j))
                                                ]
                                                [ span [] [ text nm ]
                                                , b [] [ text (String.fromInt count) ]
                                                ]
                                        )
                                        sp.el
                                    )
                                , button [ Attr.type_ "button", Attr.class "big", Events.onClick (cfg.toMsg SwapFinish) ] [ text "Fatto" ]
                                ]
                            ]


guestPauseOverlay : ViewConfig msg -> Model -> Protocol.Snapshot -> String -> Html msg
guestPauseOverlay cfg model snap meId =
    let
        d =
            Ui.dialogSpec "pause-title"

        minePz =
            snap.pi >= 0 && Guest.mine meId snap.pi snap
    in
    div [ Attr.class "ov" ]
        [ div (Shared.dialogAttrs cfg.motion cfg.motionMsg d)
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
                button [ Attr.type_ "button", Attr.class "big", Events.onClick (cfg.toMsg Resume) ] [ text "Riprendi" ]

              else
                text ""
            ]
        ]


guestMenuOverlay : ViewConfig msg -> Model -> Protocol.Snapshot -> String -> Html msg
guestMenuOverlay cfg model snap meId =
    let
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
        [ div (Shared.dialogAttrs cfg.motion cfg.motionMsg d)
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
                    ++ [ button [ Attr.type_ "button", Attr.class "big", Events.onClick (cfg.toMsg DismissMenu) ] [ text "Resta" ]
                       , button [ Attr.type_ "button", Attr.class "ghost", Events.onClick cfg.leaveTable ] [ text "Esci dal tavolo" ]
                       ]
                )
            ]
        ]
