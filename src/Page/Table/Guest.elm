module Page.Table.Guest exposing
    ( ApplyOut(..)
    , Chrome
    , Config
    , Effect(..)
    , Model
    , Msg(..)
    , Outcome(..)
    , ViewConfig
    , apply
    , applyPeer
    , applySt
    , checkHostGone
    , emptyModel
    , step
    , subscriptions
    , update
    , view
    , withSnapshot
    )

{-| Guest Table page TEA: Snapshot + nested chrome + session.
Pure loop is `apply`/`step` + Effect; `update` maps EmitAct/Media → Cmd.
st / peer / host-gone Commit live here so App.GuestLink only decodes wire.
-}

import Anim.Engine.Transition as Transition
import Browser.Dom as Dom
import Browser.Events
import Fx.Media as Media
import Fx.Overlay as Overlay exposing (Overlay)
import Html exposing (Html, text)
import Json.Encode as Encode
import Online.Connection as Conn exposing (Event(..))
import Online.FxWire as FxWire
import Online.GuestMirror as Guest
import Online.Presence as OnlinePresence
import Online.Protocol as Protocol
import Page.Lobby as Lobby
import Page.Table.Felt as Felt
import Ports
import Process
import Settings exposing (Settings)
import Task
import Time
import Ui.Dialog as Dialog


type alias Chrome =
    { fxOverlay : Overlay
    , fxGen : Int
    , slapId : Maybe Int
    , winnerName : Maybe String
    , paused : Bool
    , menuOpen : Bool
    , swapSel : Maybe Int
    , log : List String
    , tLeft : Float
    }


type alias Model =
    { guest : Guest.GuestState
    , chrome : Chrome
    , presence : OnlinePresence.Presence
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


type Outcome msg
    = Stay Model (Cmd Msg) (Cmd msg)
    | BackToLobby Lobby.Model


emptyChrome : Chrome
emptyChrome =
    { fxOverlay = Overlay.emptyOverlay
    , fxGen = 0
    , slapId = Nothing
    , winnerName = Nothing
    , paused = False
    , menuOpen = False
    , swapSel = Nothing
    , log = []
    , tLeft = 0
    }


emptyModel : Model
emptyModel =
    { guest = Guest.init
    , chrome = emptyChrome
    , presence = OnlinePresence.idle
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
        , chrome =
            { emptyChrome
                | tLeft = snap.tl
                , paused = snap.pa
                , log = snap.lg
            }
    }


stay : Model -> Cmd Msg -> Outcome msg
stay model cmd =
    Stay model cmd Cmd.none



-- APPLY (pure Snapshot fold — test seam)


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



-- ST / PEER / HOST-GONE (GuestLink wire → TEA)


applySt : Config -> Settings -> Int -> Guest.StMsg -> Model -> Outcome msg
applySt cfg settings seed msg guest0 =
    let
        fromHost =
            case Conn.hostPeer guest0.presence.connection of
                Just hp ->
                    msg.peer == hp

                Nothing ->
                    True
    in
    if not fromHost then
        stay guest0 Cmd.none

    else
        case apply msg.snap cfg guest0 of
            Closed ->
                BackToLobby (closedLobby settings seed guest0 "Tavolo chiuso.")

            Ignored ->
                stay guest0 Cmd.none

            Invalid ->
                stay guest0 Cmd.none

            Applied guest1 effects ->
                let
                    conn1 =
                        if Conn.isLobby guest1.presence.connection then
                            Conn.step MatchStarted guest1.presence.connection
                                |> Maybe.withDefault guest1.presence.connection

                        else
                            guest1.presence.connection

                    guest2 =
                        mapPresence (\p -> { p | connection = conn1, onlineStatus = "" }) guest1
                in
                stay guest2 (effectsToCmd effects)


applyPeer :
    Settings
    -> Int
    -> Model
    -> OnlinePresence.PeerOut OnlinePresence.GuestIntent msg
    -> Outcome msg
applyPeer settings seed guest0 out =
    let
        guest1 =
            { guest0 | presence = out.presence }
    in
    case out.intent of
        OnlinePresence.GuestContinue ->
            Stay guest1 Cmd.none out.cmd

        OnlinePresence.GuestPublishPresence ->
            Stay guest1
                (Task.perform (\p -> PublishPresence (toFloat (Time.posixToMillis p))) Time.now)
                out.cmd

        OnlinePresence.ReturnToLobby status ->
            BackToLobby (closedLobby settings seed guest1 status)


checkHostGone : Settings -> Int -> Int -> Model -> Outcome msg
checkHostGone settings seed token guest0 =
    case OnlinePresence.checkGone token guest0.presence of
        OnlinePresence.Ignore ->
            stay guest0 Cmd.none

        OnlinePresence.Disarm presence1 ->
            stay { guest0 | presence = presence1 } Cmd.none

        OnlinePresence.Confirmed presence1 ->
            BackToLobby
                (closedLobby settings
                    seed
                    { guest0 | presence = presence1 }
                    "Il banco ha lasciato la partita."
                )



-- UPDATE


step : Msg -> Config -> Model -> ( Model, List Effect )
step msg cfg model =
    case msg of
        Clock dtMs ->
            let
                g1 =
                    Guest.tickDisplayTl (dtMs / 1000) model.guest
            in
            ( mapChrome (\c -> { c | tLeft = g1.displayTl }) { model | guest = g1 }, [] )

        HumanTap ->
            humanTap cfg model

        ClearFx gen ->
            if gen /= model.chrome.fxGen then
                ( model, [] )

            else
                ( mapChrome (\c -> { c | fxOverlay = Overlay.emptyOverlay }) model, [] )

        PauseMenu ->
            if model.guest.snap == Nothing then
                ( model, [] )

            else
                ( mapChrome (\c -> { c | menuOpen = True }) model
                , [ Focus (Dialog.dialogSpec "pause-title").focusId ]
                )

        Resume ->
            ( mapChrome (\c -> { c | menuOpen = False }) model, [ EmitAct Protocol.Resume ] )

        DismissMenu ->
            ( mapChrome (\c -> { c | menuOpen = False }) model, [] )

        SwapToggle j ->
            case model.chrome.swapSel of
                Nothing ->
                    ( mapChrome (\c -> { c | swapSel = Just j }) model, [] )

                Just a ->
                    if a == j then
                        ( mapChrome (\c -> { c | swapSel = Nothing }) model, [] )

                    else
                        ( mapChrome (\c -> { c | swapSel = Nothing }) model
                        , [ EmitAct (Protocol.Swap a j) ]
                        )

        SwapFinish ->
            ( mapChrome (\c -> { c | swapSel = Nothing }) model, [ EmitAct Protocol.Done ] )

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
    if model.chrome.paused || model.guest.snap /= Nothing then
        Browser.Events.onAnimationFrameDelta Clock

    else
        Sub.none


humanTap : Config -> Model -> ( Model, List Effect )
humanTap cfg model =
    case ( model.guest.snap, cfg.me ) of
        ( Just snap, Just meId ) ->
            if model.chrome.menuOpen || snap.ov || snap.pa || snap.w < 0 || not (Guest.mine meId snap.w snap) then
                ( model, [] )

            else
                ( model, [ EmitAct (Protocol.Tap snap.s) ] )

        _ ->
            ( model, [] )


foldAccepted : Protocol.Snapshot -> Config -> Model -> ( Model, List Effect )
foldAccepted snap cfg model =
    let
        chrome0 =
            model.chrome

        localFx =
            FxWire.fromProtocol snap.fx

        gated =
            Media.gateSound cfg.settings.sound localFx

        overlay =
            Overlay.overlayFrom localFx

        gen =
            if Overlay.hasOverlayVisual overlay then
                chrome0.fxGen + 1

            else
                chrome0.fxGen

        clearMs =
            Overlay.overlayClearMs cfg.settings.tk overlay

        nextOverlay =
            Overlay.mergeFxOverlay overlay chrome0.fxOverlay

        media =
            Media.mediaCmds gated

        mediaEffects =
            if List.isEmpty media then
                []

            else
                [ Media media ]

        clearEffects =
            if Overlay.hasOverlayVisual overlay then
                [ SleepClearFx gen clearMs ]

            else
                []

        winnerName =
            case snap.go of
                Just go ->
                    Just go.w

                Nothing ->
                    chrome0.winnerName

        slapId =
            snap.top
                |> List.reverse
                |> List.head
                |> Maybe.map .id

        chrome1 =
            { chrome0
                | paused = snap.pa
                , menuOpen =
                    if snap.pa then
                        False

                    else
                        chrome0.menuOpen
                , swapSel =
                    if snap.pr == Nothing then
                        Nothing

                    else
                        chrome0.swapSel
                , winnerName = winnerName
                , log = snap.lg
                , tLeft = snap.tl
                , fxOverlay = nextOverlay
                , fxGen = gen
                , slapId = slapId
            }
    in
    ( { model | chrome = chrome1 }, mediaEffects ++ clearEffects )



-- HELPERS


mapChrome : (Chrome -> Chrome) -> Model -> Model
mapChrome f model =
    { model | chrome = f model.chrome }


mapPresence : (OnlinePresence.Presence -> OnlinePresence.Presence) -> Model -> Model
mapPresence f guest0 =
    { guest0 | presence = f guest0.presence }


closedLobby : Settings -> Int -> Model -> String -> Lobby.Model
closedLobby settings seed guestModel status =
    let
        wire =
            OnlinePresence.clearWatch (OnlinePresence.stepClosed guestModel.presence)

        lobby0 =
            Lobby.init { oname = settings.oname, seed = seed }
    in
    { lobby0
        | presence =
            { wire
                | onlineStatus = status
            }
        , guest = Guest.init
    }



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
            Maybe.withDefault "" (Conn.me model.presence.connection)

        codeLabel =
            Maybe.withDefault model.presence.onlineCode (Conn.code model.presence.connection)
                |> String.toUpper

        peersN =
            List.length (Conn.peers model.presence.connection)

        netNote =
            "Online · tavolo "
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

        chrome =
            model.chrome
    in
    Felt.view (feltConfig cfg)
        (Felt.fromSnapshot
            { snap = snap
            , meId = meId
            , displayTl = model.guest.displayTl
            , slapId = chrome.slapId
            , menuOpen = chrome.menuOpen
            , swapSel = chrome.swapSel
            , fxOverlay = chrome.fxOverlay
            , netNote = netNote
            }
        )


feltConfig : ViewConfig msg -> Felt.Config msg
feltConfig cfg =
    { onTap = cfg.toMsg HumanTap
    , onPauseMenu = cfg.toMsg PauseMenu
    , onResume = cfg.toMsg Resume
    , onDismissMenu = cfg.toMsg DismissMenu
    , onRequestPause = cfg.guestRequestPause
    , onLeave = cfg.leaveTable
    , onPickTarget = \i -> cfg.toMsg (PickTarget i)
    , onPlayDrawn = \i -> cfg.toMsg (PlayDrawnCard i)
    , onSwapToggle = \i -> cfg.toMsg (SwapToggle i)
    , onSwapFinish = cfg.toMsg SwapFinish
    , setSpeed = \_ -> cfg.toMsg DismissMenu
    , setAuto = cfg.setAuto
    , settings = cfg.settings
    , motion = cfg.motion
    , motionMsg = cfg.motionMsg
    , reducedMotion = cfg.reducedMotion
    }
