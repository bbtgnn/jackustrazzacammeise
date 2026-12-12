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
import Html exposing (Html, text)
import Json.Encode as Encode
import Local.Fx as Fx
import Local.Session as Session
import Local.Settings exposing (Settings, Speed(..))
import Local.Ui as Ui
import Online.Connection as Conn exposing (Connection, Role(..))
import Online.Guest as Guest
import Online.Protocol as Protocol
import Page.Table.Felt as Felt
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

        codeLabel =
            Maybe.withDefault model.onlineCode (Conn.code model.connection)
                |> String.toUpper

        peersN =
            List.length (Conn.peers model.connection)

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
    in
    Felt.view (feltConfig cfg)
        (Felt.fromSnapshot
            { snap = snap
            , meId = meId
            , displayTl = model.guest.displayTl
            , slapId = model.slapId
            , menuOpen = model.menuOpen
            , swapSel = model.swapSel
            , fxOverlay = model.fxOverlay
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
