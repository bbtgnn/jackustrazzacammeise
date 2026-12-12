module Main exposing (Model, Msg(..), Mode(..), init, main, update, view)

import Anim.Engine.Transition as Transition
import Anim.Property.Opacity as Opacity
import Anim.Property.Scale as Scale
import Browser
import Browser.Dom as Dom
import Browser.Events
import Domain
import Domain.Match as Match exposing (Action(..), Answer(..), Phase(..), Prompt(..), RegStage(..))
import Html exposing (Html, Attribute, b, br, button, div, h1, h2, header, input, li, main_, ol, p, section, small, span, text)
import Html.Attributes as Attr
import Html.Events as Events
import Json.Decode as Decode
import Local.Fx as Fx
import Local.Session as Session
import Local.Settings as Settings exposing (Settings, Speed(..))
import Local.Ui as Ui
import Ports
import Process
import Task
import Time



-- APP


main : Program () Model Msg
main =
    Browser.element
        { init = init
        , update = update
        , view = view
        , subscriptions = subscriptions
        }



-- MODEL


type Mode
    = Local
    | Online


type Screen
    = Setup
    | Table
    | Over


type alias Model =
    { mode : Mode
    , settings : Settings
    , screen : Screen
    , match : Maybe Match.Match
    , log : List String
    , paused : Bool
    , menuOpen : Bool
    , tLeft : Float
    , scheduleId : Int
    , afkLeft : Maybe Float
    , seed : Int
    , swapSel : Maybe Int
    , winnerName : Maybe String
    , fxOverlay : Fx.Overlay
    , fxGen : Int
    , slapId : Maybe Int
    , motion : Transition.AnimState
    }


type Msg
    = SetMode Mode
    | SettingsLoaded Decode.Value
    | GotSeed Time.Posix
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
    | StartMatch
    | HumanTap
    | Scheduled Int
    | Clock Float
    | PauseMenu
    | Resume
    | QuitToSetup
    | PickTarget Int
    | PlayDrawnCard Int
    | SwapToggle Int
    | SwapFinish
    | FocusNoOp
    | PeerIgnored
    | MediaIgnored
    | FxClear Int
    | MotionMsg Transition.AnimMsg



-- INIT


init : () -> ( Model, Cmd Msg )
init _ =
    ( { mode = Local
      , settings = Settings.defaults
      , screen = Setup
      , match = Nothing
      , log = []
      , paused = False
      , menuOpen = False
      , tLeft = 0
      , scheduleId = 0
      , afkLeft = Nothing
      , seed = 1
      , swapSel = Nothing
      , winnerName = Nothing
      , fxOverlay = Fx.emptyOverlay
      , fxGen = 0
      , slapId = Nothing
      , motion =
            Transition.init
                [ Opacity.init "toast" 0
                , Opacity.init "shout" 0
                , Opacity.init "modal" 1
                , Scale.init "toast" 1
                , Scale.init "shout" 1
                , Scale.init "modal" 1
                ]
      }
    , Cmd.batch
        [ Ports.settingsLoad ()
        , Task.perform GotSeed Time.now
        ]
    )



-- UPDATE


update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    case msg of
        SetMode mode ->
            persist { model | mode = mode, settings = setMode mode model.settings }

        SettingsLoaded value ->
            case Decode.decodeValue Settings.decoder value of
                Ok s ->
                    ( { model
                        | settings = Settings.clampRoster (List.length s.players) s
                        , mode =
                            if s.mode == "online" then
                                Online

                            else
                                Local
                      }
                    , Cmd.none
                    )

                Err _ ->
                    ( model, Cmd.none )

        GotSeed posix ->
            ( { model | seed = Time.posixToMillis posix }, Cmd.none )

        IncPlayers ->
            persist (setCount (List.length model.settings.players + 1) model)

        DecPlayers ->
            persist (setCount (List.length model.settings.players - 1) model)

        NameInput i name ->
            persist (mapPlayer i (\p -> { p | name = String.left 12 name }) model)

        ToggleCpu i ->
            persist (mapPlayer i (\p -> { p | cpu = not p.cpu }) model)

        SetSpeed speed ->
            persist { model | settings = let s = model.settings in { s | speed = speed } }

        SetTk tk ->
            persist { model | settings = let s = model.settings in { s | tk = tk } }

        SetAuto auto ->
            let
                s =
                    model.settings

                next =
                    { model | settings = { s | auto = auto } }

                save =
                    Ports.settingsSave (Settings.encode next.settings)
            in
            if model.screen == Table && auto then
                case model.match of
                    Just m ->
                        if Match.prompt m /= Nothing && not (seatIsCpu m (Maybe.withDefault -1 (Session.promptSeat m))) then
                            let
                                ( m2, cmd ) =
                                    afterMatch next (Match.autoResolve m) True
                            in
                            ( m2, Cmd.batch [ save, cmd ] )

                        else if Match.isWaiting m then
                            let
                                ( m2, cmd ) =
                                    afterMatch next (Match.apply Step { m | waiting = False }) True
                            in
                            ( m2, Cmd.batch [ save, cmd ] )

                        else
                            ( next, save )

                    Nothing ->
                        ( next, save )

            else
                ( next, save )

        SetSound sound ->
            persist { model | settings = let s = model.settings in { s | sound = sound } }

        IncMin ->
            persist (bumpMin 1 model)

        DecMin ->
            persist (bumpMin -1 model)

        StartMatch ->
            if model.mode /= Local then
                ( model, Cmd.none )

            else
                beginMatch model

        HumanTap ->
            case model.match of
                Just m ->
                    if model.paused || model.menuOpen || Match.isOver m || not (Match.isWaiting m) then
                        ( model, Cmd.none )

                    else
                        afterMatch model (Match.apply Step { m | waiting = False }) True

                Nothing ->
                    ( model, Cmd.none )

        Scheduled sid ->
            if sid /= model.scheduleId then
                ( model, Cmd.none )

            else
                runSchedule model

        Clock dt ->
            tickClock dt model

        PauseMenu ->
            if model.screen /= Table || model.match == Nothing then
                ( model, Cmd.none )

            else if model.paused then
                ( { model | menuOpen = True }
                , focusId (Ui.dialogSpec "pause-title").focusId
                )

            else
                ( { model
                    | paused = True
                    , menuOpen = True
                    , afkLeft = Just (toFloat Match.afkMs)
                    , log = pushLog "Pausa (max 10 secondi)." model.log
                    , motion = animateModal model.motion
                  }
                , focusId (Ui.dialogSpec "pause-title").focusId
                )

        Resume ->
            resumePlay False model
                |> withFocus Ui.pauseFocusRestore

        QuitToSetup ->
            ( { model
                | screen = Setup
                , match = Nothing
                , paused = False
                , menuOpen = False
                , log = []
                , afkLeft = Nothing
                , swapSel = Nothing
                , winnerName = Nothing
                , scheduleId = model.scheduleId + 1
                , fxOverlay = Fx.emptyOverlay
                , slapId = Nothing
              }
            , Cmd.none
            )

        PickTarget idx ->
            applyAnswer (PickFromTarget idx) model

        PlayDrawnCard idx ->
            applyAnswer (PlayDrawn idx) model

        SwapToggle j ->
            case model.swapSel of
                Nothing ->
                    ( { model | swapSel = Just j }, Cmd.none )

                Just a ->
                    if a == j then
                        ( { model | swapSel = Nothing }, Cmd.none )

                    else
                        applyAnswer (SwapSeats a j) { model | swapSel = Nothing }

        SwapFinish ->
            applyAnswer Done { model | swapSel = Nothing }

        FocusNoOp ->
            ( model, Cmd.none )

        PeerIgnored ->
            ( model, Cmd.none )

        MediaIgnored ->
            ( model, Cmd.none )

        FxClear gen ->
            if gen /= model.fxGen then
                ( model, Cmd.none )

            else
                ( { model | fxOverlay = Fx.emptyOverlay }, Cmd.none )

        MotionMsg animMsg ->
            let
                ( motion, _ ) =
                    Transition.update animMsg model.motion
            in
            ( { model | motion = motion }, Cmd.none )



-- MATCH FLOW


beginMatch : Model -> ( Model, Cmd Msg )
beginMatch model =
    let
        players =
            model.settings.players

        n =
            List.length players

        seed1 =
            modBy 2147483647 (model.seed * 1103515245 + 12345)

        deck =
            Session.shuffleDeck seed1 Match.buildDeck

        dealer =
            modBy n seed1

        names =
            List.indexedMap
                (\i p ->
                    let
                        trimmed =
                            String.trim p.name
                    in
                    if trimmed == "" then
                        "Giocatore " ++ String.fromInt (i + 1)

                    else
                        trimmed
                )
                players

        m0 =
            Session.startMatch
                { names = names
                , cpus = List.map .cpu players
                , dealer = dealer
                , deck = deck
                , minSeconds = model.settings.min
                }

        dealerName =
            Session.seatName m0 dealer

        nextName =
            Session.seatName m0 (Match.nextSeat m0)

        centerN =
            List.length (Match.center m0)

        logs =
            ([ "Mazziere: " ++ dealerName ++ ". Comincia " ++ nextName ++ "." ]
                ++ (if centerN > 0 then
                        [ String.fromInt centerN ++ " carte avanzate vanno al centro." ]

                    else
                        []
                   )
            )
                |> List.reverse

        sid =
            model.scheduleId + 1
    in
    ( { model
        | screen = Table
        , match = Just m0
        , log = logs
        , paused = False
        , menuOpen = False
        , tLeft = toFloat (Match.timerSet m0)
        , scheduleId = sid
        , afkLeft = Nothing
        , swapSel = Nothing
        , winnerName = Nothing
        , seed = seed1
        , fxOverlay = Fx.emptyOverlay
        , slapId = Nothing
      }
    , schedule sid 900
    )


runSchedule : Model -> ( Model, Cmd Msg )
runSchedule model =
    case model.match of
        Nothing ->
            ( model, Cmd.none )

        Just m ->
            if not (Session.canSchedule model.paused (Match.isOver m)) || model.menuOpen then
                ( model, Cmd.none )

            else if Match.prompt m /= Nothing then
                let
                    seat =
                        Maybe.withDefault -1 (Session.promptSeat m)
                in
                if seatIsCpu m seat || model.settings.auto then
                    afterMatch model (Match.autoStep m) True

                else
                    ( { model | afkLeft = Just (toFloat Match.afkMs) }
                    , focusId (promptDialog (Match.prompt m)).focusId
                    )

            else if Session.needsHumanTap model.settings.auto m then
                let
                    m1 =
                        Match.beginWait m
                in
                ( { model | match = Just m1, afkLeft = Just (toFloat Match.afkMs) }, Cmd.none )

            else
                afterMatch model (Match.apply Step m) True


afterMatch : Model -> Match.Match -> Bool -> ( Model, Cmd Msg )
afterMatch model m reschedule =
    let
        over =
            Match.isOver m

        winnerName =
            Match.winner m
                |> Maybe.map (Session.seatName m)

        screen =
            if over then
                Over

            else
                Table

        sid =
            model.scheduleId + 1

        events =
            case model.match of
                Just prev ->
                    Fx.diff prev m

                Nothing ->
                    []

        gated =
            Fx.gateSound model.settings.sound events

        hold =
            Fx.scheduleHold model.settings.tk events

        delay =
            Session.delayMs model.settings.speed (Match.phase m) + hold

        overlay =
            Fx.overlayFrom events

        gen =
            if overlay.toast /= Nothing || overlay.shout /= Nothing then
                model.fxGen + 1

            else
                model.fxGen

        showMs =
            max (Fx.tkMs model.settings.tk).show
                (if overlay.shout /= Nothing then
                    1350

                 else
                    0
                )

        hadPrompt =
            case model.match of
                Just prev ->
                    Match.prompt prev /= Nothing

                Nothing ->
                    False

        promptGone =
            hadPrompt && Match.prompt m == Nothing

        promptAppeared =
            case model.match of
                Just prev ->
                    Match.prompt prev == Nothing && Match.prompt m /= Nothing

                Nothing ->
                    Match.prompt m /= Nothing

        motion =
            model.motion
                |> (\st ->
                        if overlay.toast /= Nothing then
                            animateToast st

                        else
                            st
                   )
                |> (\st ->
                        if overlay.shout /= Nothing then
                            animateShout st

                        else
                            st
                   )
                |> (\st ->
                        if promptAppeared || over then
                            animateModal st

                        else
                            st
                   )

        schedCmd =
            if over || not reschedule || model.paused then
                Cmd.none

            else
                schedule sid delay

        focusCmd =
            if promptGone && not over then
                focusId Ui.promptFocusRestore

            else
                Cmd.none

        mediaCmd =
            gated
                |> Fx.mediaCmds
                |> List.map Ports.mediaCmd
                |> Cmd.batch

        clearCmd =
            if overlay.toast /= Nothing || overlay.shout /= Nothing then
                Process.sleep (toFloat showMs)
                    |> Task.perform (\_ -> FxClear gen)

            else
                Cmd.none

        nextOverlay =
            if overlay.toast == Nothing && overlay.shout == Nothing then
                model.fxOverlay

            else
                { toast =
                    case overlay.toast of
                        Just t ->
                            Just t

                        Nothing ->
                            model.fxOverlay.toast
                , shout =
                    case overlay.shout of
                        Just w ->
                            Just w

                        Nothing ->
                            model.fxOverlay.shout
                }
    in
    ( { model
        | match = Just m
        , screen = screen
        , winnerName = winnerName
        , scheduleId = sid
        , afkLeft = Nothing
        , swapSel =
            if Match.prompt m == Nothing then
                Nothing

            else
                model.swapSel
        , fxOverlay = nextOverlay
        , fxGen = gen
        , slapId = Fx.slapCardId model.match m
        , motion = motion
      }
    , Cmd.batch [ schedCmd, focusCmd, mediaCmd, clearCmd ]
    )


applyAnswer : Answer -> Model -> ( Model, Cmd Msg )
applyAnswer ans model =
    case model.match of
        Just m ->
            if model.paused || Match.isOver m then
                ( model, Cmd.none )

            else
                afterMatch model (Match.apply (Answer ans) m) True

        Nothing ->
            ( model, Cmd.none )


resumePlay : Bool -> Model -> ( Model, Cmd Msg )
resumePlay auto model =
    case model.match of
        Nothing ->
            ( model, Cmd.none )

        Just m ->
            if not model.paused then
                ( { model | menuOpen = False }, Cmd.none )

            else
                let
                    base =
                        { model | paused = False, menuOpen = False, afkLeft = Nothing }

                    sid =
                        model.scheduleId + 1
                in
                if auto then
                    if Match.isWaiting m then
                        afterMatch
                            { base | log = pushLog "Pausa finita: si riparte." model.log, scheduleId = sid }
                            (Match.apply Step { m | waiting = False })
                            True

                    else if Match.prompt m /= Nothing then
                        afterMatch
                            { base | log = pushLog "Pausa finita: si riparte." model.log, scheduleId = sid }
                            (Match.autoStep m)
                            True

                    else
                        ( { base | scheduleId = sid, log = pushLog "Pausa finita: si riparte." model.log }
                        , schedule sid 300
                        )

                else
                    ( { base | scheduleId = sid }
                    , schedule sid 300
                    )


tickClock : Float -> Model -> ( Model, Cmd Msg )
tickClock dtMs model =
    case model.match of
        Nothing ->
            ( model, Cmd.none )

        Just m ->
            if Match.isOver m then
                ( model, Cmd.none )

            else if model.paused then
                case model.afkLeft of
                    Just left ->
                        let
                            left1 =
                                left - dtMs
                        in
                        if left1 <= 0 then
                            resumePlay True model

                        else
                            ( { model | afkLeft = Just left1 }, Cmd.none )

                    Nothing ->
                        ( model, Cmd.none )

            else
                let
                    -- AFK on wait / human prompt
                    afkCmd =
                        case model.afkLeft of
                            Just left ->
                                let
                                    left1 =
                                        left - dtMs
                                in
                                if left1 <= 0 then
                                    if Match.isWaiting m then
                                        Just
                                            (afterMatch
                                                { model
                                                    | log =
                                                        pushLog
                                                            (Session.afkWaitLog (Session.seatName m (Match.nextSeat m)))
                                                            model.log
                                                }
                                                (Match.apply ExpireAfk m)
                                                True
                                            )

                                    else if Match.prompt m /= Nothing then
                                        let
                                            nm =
                                                Session.promptSeat m
                                                    |> Maybe.map (Session.seatName m)
                                                    |> Maybe.withDefault "Qualcuno"
                                        in
                                        Just
                                            (afterMatch
                                                { model | log = pushLog (Session.afkPromptLog nm) model.log }
                                                (Match.apply ExpireAfk m)
                                                True
                                            )

                                    else
                                        Just ( { model | afkLeft = Nothing }, Cmd.none )

                                else
                                    Just ( { model | afkLeft = Just left1 }, Cmd.none )

                            Nothing ->
                                Nothing
                in
                case afkCmd of
                    Just result ->
                        result

                    Nothing ->
                        if Match.timerExpired m || Match.phase m /= Play || model.menuOpen then
                            ( model, Cmd.none )

                        else
                            let
                                t1 =
                                    model.tLeft - dtMs / 1000
                            in
                            if t1 <= 0 then
                                afterMatch
                                    { model | tLeft = 0, log = pushLog "Tempo scaduto!" model.log }
                                    (Match.apply ExpireTimer m)
                                    True

                            else
                                ( { model | tLeft = t1 }, Cmd.none )


schedule : Int -> Int -> Cmd Msg
schedule sid ms =
    Process.sleep (toFloat ms)
        |> Task.perform (\_ -> Scheduled sid)



-- SETTINGS HELPERS


persist : Model -> ( Model, Cmd Msg )
persist model =
    ( model, Ports.settingsSave (Settings.encode model.settings) )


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


seatIsCpu : Match.Match -> Int -> Bool
seatIsCpu m i =
    Match.seats m
        |> List.drop i
        |> List.head
        |> Maybe.map .cpu
        |> Maybe.withDefault True


pushLog : String -> List String -> List String
pushLog line log =
    List.take 30 (line :: log)


focusId : String -> Cmd Msg
focusId id =
    Task.attempt (\_ -> FocusNoOp) (Dom.focus id)


withFocus : String -> ( Model, Cmd Msg ) -> ( Model, Cmd Msg )
withFocus id ( model, cmd ) =
    ( model, Cmd.batch [ cmd, focusId id ] )


promptDialog : Maybe Prompt -> Ui.DialogSpec
promptDialog prompt =
    case prompt of
        Just (Swap _) ->
            Ui.dialogSpec "prompt-swap-title"

        _ ->
            Ui.dialogSpec "prompt-rg-title"


dialogAttrs : Model -> Ui.DialogSpec -> List (Attribute Msg)
dialogAttrs model d =
    [ Attr.class "modal"
    , Attr.attribute "role" d.role
    , Attr.attribute "aria-modal" d.ariaModal
    , Attr.attribute "aria-labelledby" d.ariaLabelledby
    ]
        ++ Transition.attributes "modal" model.motion
        ++ Transition.events MotionMsg


dialogTitle : Ui.DialogSpec -> String -> Html Msg
dialogTitle d label =
    h2 [ Attr.id d.ariaLabelledby, Attr.tabindex -1 ] [ text label ]


afkCountdownBar : Maybe Float -> Html Msg
afkCountdownBar afkLeft =
    case afkLeft of
        Nothing ->
            text ""

        Just left ->
            let
                f =
                    Session.afkFraction left (toFloat Match.afkMs)
            in
            b
                [ Attr.class "tb"
                , Attr.attribute "aria-hidden" "true"
                , Attr.style "transform" ("scaleX(" ++ String.fromFloat f ++ ")")
                ]
                []


afkModalBar : Maybe Float -> Html Msg
afkModalBar afkLeft =
    case afkLeft of
        Nothing ->
            text ""

        Just _ ->
            div [ Attr.class "mtb" ] [ afkCountdownBar afkLeft ]


afkSeatIndex : Model -> Match.Match -> Maybe Int
afkSeatIndex model m =
    case model.afkLeft of
        Nothing ->
            Nothing

        Just _ ->
            if model.paused then
                Nothing

            else if Match.isWaiting m then
                Just (Match.nextSeat m)

            else
                Session.promptSeat m



-- SUBSCRIPTIONS


subscriptions : Model -> Sub Msg
subscriptions model =
    Sub.batch
        [ Ports.peerSub (\_ -> PeerIgnored)
        , Ports.mediaSub (\_ -> MediaIgnored)
        , Ports.settingsLoaded SettingsLoaded
        , if model.screen == Table || model.paused then
            Browser.Events.onAnimationFrameDelta Clock

          else
            Sub.none
        ]



-- VIEW


view : Model -> Html Msg
view model =
    case model.screen of
        Setup ->
            viewSetup model

        Table ->
            viewTable model

        Over ->
            viewOver model


viewSetup : Model -> Html Msg
viewSetup model =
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
                [ modeButton Local "Su questo telefono" (model.mode == Local)
                , modeButton Online "Gioca online" (model.mode == Online)
                ]
            , case model.mode of
                Local ->
                    div [ Attr.class "opt", Attr.id "localp" ]
                        [ h2 [] [ text "Giocatori" ]
                        , div [ Attr.class "stp" ]
                            [ button [ Attr.type_ "button", Attr.attribute "aria-label" "Meno giocatori", Events.onClick DecPlayers ] [ text "−" ]
                            , Html.node "output" [ Attr.id "np" ] [ text (String.fromInt n) ]
                            , button [ Attr.type_ "button", Attr.attribute "aria-label" "Più giocatori", Events.onClick IncPlayers ] [ text "+" ]
                            ]
                        , div [ Attr.id "plist", Attr.class "opt" ]
                            (List.indexedMap playerRow s.players)
                        , p [ Attr.class "note" ]
                            [ text "Tocca CPU o Umano per decidere chi gioca davvero. Con più umani vi passate il telefono." ]
                        ]

                Online ->
                    div [ Attr.class "opt", Attr.id "onlinep" ]
                        [ h2 [] [ text "Gioca online" ]
                        , p [ Attr.class "note" ]
                            [ text "Ognuno gioca dal suo telefono. Chi crea il tavolo fa da banco: tiene la partita e deve restare con la pagina aperta fino alla fine." ]
                        , p [ Attr.class "warn" ] [ text "Online arriva dopo. Per ora gioca in locale." ]
                        ]
            , div [ Attr.id "timerp", Attr.class "opt" ]
                [ h2 [] [ text "Timer" ]
                , div [ Attr.class "stp" ]
                    [ button [ Attr.type_ "button", Attr.attribute "aria-label" "Meno minuti", Events.onClick DecMin ] [ text "−" ]
                    , Html.node "output" [ Attr.id "tmin" ] [ text (String.fromInt mins ++ " min") ]
                    , button [ Attr.type_ "button", Attr.attribute "aria-label" "Più minuti", Events.onClick IncMin ] [ text "+" ]
                    ]
                , p [ Attr.class "note", Attr.id "tnote" ]
                    [ text ("Da regolamento con " ++ String.fromInt n ++ " giocatori: " ++ String.fromInt band ++ " minuti.") ]
                ]
            , h2 [] [ text "Opzioni" ]
            , speedSeg "Velocità della CPU" s.speed SetSpeed
            , speedSeg "Velocità delle prese" s.tk SetTk
            , div [ Attr.class "opt", Attr.id "autop" ]
                [ span [] [ text "Il tuo scarto" ]
                , div [ Attr.class "seg" ]
                    [ segBool False "Tocchi tu" (not s.auto) (SetAuto False)
                    , segBool True "Automatico" s.auto (SetAuto True)
                    ]
                ]
            , div [ Attr.class "opt" ]
                [ span [] [ text "Suoni" ]
                , div [ Attr.class "seg" ]
                    [ segBool True "Sì" s.sound (SetSound True)
                    , segBool False "No" (not s.sound) (SetSound False)
                    ]
                ]
            , if model.mode == Local then
                button [ Attr.type_ "button", Attr.id "go", Attr.class "big", Events.onClick StartMatch ] [ text "Si gioca!" ]

              else
                text ""
            ]
        ]


playerRow : Int -> Settings.PlayerSetup -> Html Msg
playerRow i p =
    div [ Attr.class "prow" ]
        [ input
            [ Attr.class "tx"
            , Attr.type_ "text"
            , Attr.value p.name
            , Attr.maxlength 12
            , Attr.attribute "aria-label" ("Nome giocatore " ++ String.fromInt (i + 1))
            , Events.onInput (NameInput i)
            ]
            []
        , button
            [ Attr.type_ "button"
            , Attr.classList [ ( "tog", True ), ( "on", not p.cpu ) ]
            , Events.onClick (ToggleCpu i)
            ]
            [ text
                (if p.cpu then
                    "CPU"

                 else
                    "Umano"
                )
            ]
        ]


modeButton : Mode -> String -> Bool -> Html Msg
modeButton mode label pressed =
    button
        [ Attr.type_ "button"
        , Attr.attribute "aria-pressed"
            (if pressed then
                "true"

             else
                "false"
            )
        , Events.onClick (SetMode mode)
        ]
        [ text label ]


speedSeg : String -> Speed -> (Speed -> Msg) -> Html Msg
speedSeg title current toMsg =
    div [ Attr.class "opt" ]
        [ span [] [ text title ]
        , div [ Attr.class "seg" ]
            [ segSpeed Slow "Lenta" current toMsg
            , segSpeed Norm "Normale" current toMsg
            , segSpeed Fast "Veloce" current toMsg
            ]
        ]


segSpeed : Speed -> String -> Speed -> (Speed -> Msg) -> Html Msg
segSpeed v label current toMsg =
    button
        [ Attr.type_ "button"
        , Attr.attribute "aria-pressed"
            (if v == current then
                "true"

             else
                "false"
            )
        , Events.onClick (toMsg v)
        ]
        [ text label ]


segBool : Bool -> String -> Bool -> Msg -> Html Msg
segBool _ label pressed msg =
    button
        [ Attr.type_ "button"
        , Attr.attribute "aria-pressed"
            (if pressed then
                "true"

             else
                "false"
            )
        , Events.onClick msg
        ]
        [ text label ]


viewTable : Model -> Html Msg
viewTable model =
    case model.match of
        Nothing ->
            text ""

        Just m ->
            let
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
            in
            main_ [ Attr.id "game", Attr.class "shell game" ]
                [ header [ Attr.class "top" ]
                    [ div [ Attr.class "tbox" ]
                        [ span
                            [ Attr.id "tm"
                            , Attr.classList [ ( "low", model.tLeft <= 30 && not (Match.timerExpired m) ) ]
                            ]
                            [ text
                                (if Match.phase m == Match.Timer || Match.timerExpired m then
                                    "0:00"

                                 else
                                    Session.formatTimer (floor model.tLeft)
                                )
                            ]
                        , small [ Attr.id "tx" ]
                            [ text (String.fromInt (Match.discardX m) ++ " da scartare") ]
                        ]
                    , button [ Attr.type_ "button", Attr.id "pause", Attr.class "ic", Attr.attribute "aria-label" "Pausa e menu", Events.onClick PauseMenu ] [ text "II" ]
                    ]
                , div [ Attr.id "felt", Attr.class "felt" ]
                    (List.indexedMap (seatChip model n me turn m) seats
                        ++ [ div [ Attr.class "mid" ]
                                [ div [ Attr.id "pile", Attr.class "pile" ]
                                    (if List.isEmpty topCards then
                                        [ div [ Attr.class "empty" ] [ text "mazzo\nvuoto" ] ]

                                     else
                                        List.indexedMap (\i c -> viewCard model.slapId c i) topCards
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
                    )
                , div
                    [ Attr.id "claim"
                    , Attr.classList [ ( "claim", True ), ( "hot", hot ) ]
                    ]
                    [ text claim ]
                , ol [ Attr.id "log", Attr.class "log" ]
                    (List.map (\line -> li [] [ text line ]) model.log)
                , button
                    [ Attr.type_ "button"
                    , Attr.id "act"
                    , Attr.class "act"
                    , Attr.disabled (not waiting || model.paused)
                    , Events.onClick HumanTap
                    ]
                    [ span [ Attr.class "back" ] []
                    , span [ Attr.class "al" ]
                        [ b [ Attr.id "aw" ] [ text (actTitle m waiting) ]
                        , small [ Attr.id "as" ]
                            [ text
                                (if waiting then
                                    "Tocca per scartare"

                                 else if model.paused then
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
                        [ if waiting && not model.paused then
                            afkCountdownBar model.afkLeft

                          else
                            text ""
                        ]
                    ]
                , fxOverlays model
                , promptOverlay model m
                , if model.menuOpen then
                    pauseOverlay model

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


seatChip : Model -> Int -> Int -> Int -> Match.Match -> Int -> Match.Seat -> Html Msg
seatChip model n me turn m i seat =
    let
        angle =
            pi / 2 + toFloat (modBy n (i - me)) * 2 * pi / toFloat n

        x =
            50 + 40 * cos angle

        y =
            50 + 40 * sin angle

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
            afkSeatIndex model m == Just i
    in
    div
        ([ Attr.classList
            [ ( "seat", True )
            , ( "hum", not seat.cpu )
            , ( "turn", alive && i == turn && not (Match.isOver m) )
            , ( "out", not alive )
            , ( "mine", canTap )
            ]
         , Attr.attribute "data-seat" (String.fromInt i)
         , Attr.style "left" (String.fromFloat x ++ "%")
         , Attr.style "top" (String.fromFloat y ++ "%")
         ]
            ++ (if canTap then
                    [ Events.onClick HumanTap ]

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
                    afkCountdownBar model.afkLeft

                  else
                    text ""
                ]
            ]
        ]


viewCard : Maybe Int -> Match.Card -> Int -> Html Msg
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


promptOverlay : Model -> Match.Match -> Html Msg
promptOverlay model m =
    case Match.prompt m of
        Nothing ->
            text ""

        Just prompt ->
            let
                seat =
                    Maybe.withDefault -1 (Session.promptSeat m)

                human =
                    not (seatIsCpu m seat) && not model.settings.auto
            in
            if not human || model.paused then
                text ""

            else
                case prompt of
                    Regolamento r ->
                        let
                            d =
                                Ui.dialogSpec "prompt-rg-title"
                        in
                        div [ Attr.class "ov" ]
                            [ div (dialogAttrs model d)
                                [ dialogTitle d "Carta Regolamento"
                                , afkModalBar model.afkLeft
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
                                                                , Events.onClick (PickTarget idx)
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
                                                            , Events.onClick (PlayDrawnCard idx)
                                                            ]
                                                             [ viewCard Nothing drawn.card 0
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
                            [ div (dialogAttrs model d)
                                [ dialogTitle d "Jack Rosso"
                                , afkModalBar model.afkLeft
                                , p [] [ text "Tocca due mazzi per scambiarli, poi Fatto." ]
                                , div [ Attr.class "sw" ]
                                    (List.map
                                        (\j ->
                                            let
                                                selected =
                                                    model.swapSel == Just j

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
                                                , Events.onClick (SwapToggle j)
                                                ]
                                                [ span [] [ text nm ]
                                                , b [] [ text (String.fromInt count) ]
                                                ]
                                        )
                                        sp.eligible
                                    )
                                , button [ Attr.type_ "button", Attr.class "big", Events.onClick SwapFinish ] [ text "Fatto" ]
                                ]
                            ]


pauseOverlay : Model -> Html Msg
pauseOverlay model =
    let
        d =
            Ui.dialogSpec "pause-title"
    in
    div [ Attr.class "ov" ]
        [ div (dialogAttrs model d)
            [ dialogTitle d "Pausa"
            , afkModalBar model.afkLeft
            , p [] [ text "La pausa dura al massimo 10 secondi: poi si riparte." ]
            , speedSeg "Velocità della CPU" model.settings.speed SetSpeed
            , div [ Attr.class "opt" ]
                [ span [] [ text "Autoplay" ]
                , div [ Attr.class "seg" ]
                    [ segBool False "Tocchi tu" (not model.settings.auto) (SetAuto False)
                    , segBool True "Automatico" model.settings.auto (SetAuto True)
                    ]
                ]
            , div [ Attr.class "row" ]
                [ button [ Attr.type_ "button", Attr.class "big", Events.onClick Resume ] [ text "Riprendi" ]
                , button [ Attr.type_ "button", Attr.class "ghost", Events.onClick QuitToSetup ] [ text "Esci dalla partita" ]
                ]
            ]
        ]


viewOver : Model -> Html Msg
viewOver model =
    let
        w =
            Maybe.withDefault "Nessuno" model.winnerName
    in
    main_ [ Attr.class "shell" ]
        [ fxOverlays model
        , div [ Attr.class "ov" ]
            [ div
                (Attr.class "modal"
                    :: Transition.attributes "modal" model.motion
                    ++ Transition.events MotionMsg
                )
                [ h2 [] [ text "Partita finita" ]
                , p [] [ text ("Vince " ++ w ++ ".") ]
                , ol [ Attr.class "rank" ]
                    (case model.match of
                        Just m ->
                            Match.seats m
                                |> List.sortBy
                                    (\s ->
                                        if s.alive then
                                            -99

                                        else
                                            -s.outOrder
                                    )
                                |> List.map (\s -> li [] [ text s.name ])

                        Nothing ->
                            []
                    )
                , button [ Attr.type_ "button", Attr.class "big", Events.onClick QuitToSetup ] [ text "Torna al setup" ]
                ]
            ]
        ]


fxOverlays : Model -> Html Msg
fxOverlays model =
    div []
        [ case model.fxOverlay.toast of
            Just t ->
                div
                    (Attr.classList [ ( "toast", True ), ( "on", True ) ]
                        :: Attr.attribute "aria-live" "assertive"
                        :: Transition.attributes "toast" model.motion
                        ++ Transition.events MotionMsg
                    )
                    [ b [] (toastLetters t.big 35)
                    , if String.isEmpty t.sub then
                        text ""

                      else
                        Html.node "em" [] [ text t.sub ]
                    ]

            Nothing ->
                text ""
        , case model.fxOverlay.shout of
            Just w ->
                case shoutSpec w of
                    Just ( label, cls ) ->
                        div
                            (Attr.class ("sh " ++ cls)
                                :: Transition.attributes "shout" model.motion
                                ++ Transition.events MotionMsg
                            )
                            [ div [ Attr.class "rays" ] []
                            , div [ Attr.class "tx" ]
                                (toastLetters label
                                    (if cls == "c" then
                                        24

                                     else
                                        60
                                    )
                                )
                            ]

                    Nothing ->
                        text ""

            Nothing ->
                text ""
        ]


toastLetters : String -> Int -> List (Html Msg)
toastLetters s step =
    String.toList s
        |> List.indexedMap
            (\k ch ->
                if ch == ' ' then
                    span [ Attr.class "sp" ] [ text " " ]

                else
                    span
                        [ Attr.style "--d" (String.fromInt (k * step) ++ "ms")
                        , Attr.style "--k" (String.fromInt k)
                        ]
                        [ text (String.fromChar ch) ]
            )


shoutSpec : String -> Maybe ( String, String )
shoutSpec w =
    case w of
        "culo" ->
            Just ( "PIGLIATO 'NTO CULU", "c" )

        "papi" ->
            Just ( "PAPI", "p" )

        "mama" ->
            Just ( "MAMACITA", "m" )

        "dead" ->
            Just ( "DEATH PEOPLE", "d" )

        _ ->
            Nothing


animateToast : Transition.AnimState -> Transition.AnimState
animateToast st =
    Transition.animate st <|
        Transition.for "toast"
            >> Transition.duration 320
            >> Opacity.begin
            >> Opacity.from 0
            >> Opacity.to 1
            >> Opacity.end
            >> Scale.begin
            >> Scale.from 0.6
            >> Scale.to 1
            >> Scale.end


animateShout : Transition.AnimState -> Transition.AnimState
animateShout st =
    Transition.animate st <|
        Transition.for "shout"
            >> Transition.duration 420
            >> Opacity.begin
            >> Opacity.from 0
            >> Opacity.to 1
            >> Opacity.end
            >> Scale.begin
            >> Scale.from 0.3
            >> Scale.to 1
            >> Scale.end


animateModal : Transition.AnimState -> Transition.AnimState
animateModal st =
    Transition.animate st <|
        Transition.for "modal"
            >> Transition.duration 280
            >> Opacity.begin
            >> Opacity.from 0
            >> Opacity.to 1
            >> Opacity.end
            >> Scale.begin
            >> Scale.from 0.92
            >> Scale.to 1
            >> Scale.end
