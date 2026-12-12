module Page.Table.Host exposing
    ( Config
    , Deal
    , Effect(..)
    , Model
    , Msg(..)
    , Session
    , ViewConfig
    , begin
    , effectsToCmd
    , emptyModel
    , match
    , rematch
    , sessionOf
    , step
    , subscriptions
    , update
    , view
    , withMatch
    , withSession
    )

{-| Host Table page TEA: Match + host chrome + protocol + online session.
Pure play loop is `begin`/`rematch`/`step` + Effect (test seam); `update` maps Effect → Cmd (incl. Broadcast).
-}

import Anim.Engine.Transition as Transition
import Browser.Dom as Dom
import Browser.Events
import Domain.Match as Match exposing (Match, Prompt(..), RegStage(..))
import Html exposing (Html, b, button, div, header, li, main_, ol, p, small, span, text)
import Html as Html
import Html.Attributes as Attr
import Html.Events as Events
import Json.Encode as Encode
import Local.Fx as Fx
import Local.Settings as Settings exposing (Settings, Speed(..))
import Local.Session as Session
import Local.Ui as Ui
import Online.Connection as Conn exposing (Connection, Role(..))
import Online.Host as Host
import Online.Protocol as Protocol
import Page.Table.Shared as Shared
import Ports
import Process
import Task
import Time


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
    { match : Match
    , paused : Bool
    , menuOpen : Bool
    , tLeft : Float
    , scheduleId : Int
    , afkLeft : Maybe Float
    , winnerName : Maybe String
    , fxOverlay : Fx.Overlay
    , fxGen : Int
    , slapId : Maybe Int
    , log : List String
    , swapSel : Maybe Int
    , seed : Int
    , waitSeq : Int
    , fxq : List Protocol.FxEvent
    , pauseSeat : Int
    , episode : String
    , seq : Int
    , bindings : List Host.Binding
    , cpuFill : Int
    , lastSent : Float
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
    , autoForSeat : Int -> Bool
    }


type alias ViewConfig msg =
    { toMsg : Msg -> msg
    , setSpeed : Speed -> msg
    , setAuto : Bool -> msg
    , leaveTable : msg
    , motionMsg : Transition.AnimMsg -> msg
    , settings : Settings
    , motion : Transition.AnimState
    , reducedMotion : Bool
    , autoForSeat : Int -> Bool
    }


type alias Deal =
    { plans : List Host.SeatPlan
    , seed : Int
    , minSeconds : Maybe Int
    , scheduleId : Int
    , fxGen : Int
    }


type Msg
    = Scheduled Int
    | Clock Float
    | HumanTap
    | Answer Match.Answer
    | Resume Bool
    | ClearFx Int
    | AutoKick
    | Pause { pauseSeat : Int }
    | Commit Match Bool
    | PauseMenu { pauseSeat : Int }
    | SwapToggle Int
    | SwapFinish
    | PickTarget Int
    | PlayDrawnCard Int
    | FocusNoOp
    | MarkSent Float
    | PublishPresence Float
    | PeerLeaveAfterClosed


type Effect
    = Schedule Int Int
    | Media (List Encode.Value)
    | Focus String
    | SleepClearFx Int Int
    | Broadcast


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
    withMatch (Match.deal { names = [ "A", "B" ], dealer = 0, deck = Match.buildDeck })


withMatch : Match -> Model
withMatch m =
    withSession idleSession
        { match = m
        , paused = False
        , menuOpen = False
        , tLeft = toFloat (Match.timerSet m)
        , scheduleId = 0
        , afkLeft = Nothing
        , winnerName = Nothing
        , fxOverlay = Fx.emptyOverlay
        , fxGen = 0
        , slapId = Nothing
        , log = []
        , swapSel = Nothing
        , seed = 1
        , waitSeq = 0
        , fxq = []
        , pauseSeat = -1
        , episode = ""
        , seq = 0
        , bindings = []
        , cpuFill = 0
        , lastSent = 0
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


match : Model -> Match
match model =
    model.match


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



-- BEGIN / REMATCH


begin : Config -> Deal -> Session -> List Host.Binding -> Int -> ( Model, List Effect )
begin _ deal session bindings cpuFill =
    dealMatch deal session bindings cpuFill


rematch : Config -> Deal -> Session -> List Host.Binding -> Int -> Model -> ( Model, List Effect )
rematch _ deal session bindings cpuFill _ =
    dealMatch deal session bindings cpuFill


dealMatch : Deal -> Session -> List Host.Binding -> Int -> ( Model, List Effect )
dealMatch deal session bindings cpuFill =
    let
        plans =
            deal.plans

        n =
            List.length plans

        seed1 =
            modBy 2147483647 (deal.seed * 1103515245 + 12345)

        deck =
            Session.shuffleDeck seed1 Match.buildDeck

        dealer =
            modBy (max 1 n) seed1

        m0 =
            Session.startMatch
                { names = List.map .name plans
                , cpus = List.map .cpu plans
                , dealer = dealer
                , deck = deck
                , minSeconds = deal.minSeconds
                }

        episode =
            "e" ++ String.fromInt seed1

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
            deal.scheduleId + 1

        model =
            withSession session
                { match = m0
                , paused = False
                , menuOpen = False
                , tLeft = toFloat (Match.timerSet m0)
                , scheduleId = sid
                , afkLeft = Nothing
                , winnerName = Nothing
                , fxOverlay = Fx.emptyOverlay
                , fxGen = deal.fxGen
                , slapId = Nothing
                , log = logs
                , swapSel = Nothing
                , seed = seed1
                , waitSeq = 0
                , fxq = []
                , pauseSeat = -1
                , episode = episode
                , seq = 0
                , bindings = bindings
                , cpuFill = cpuFill
                , lastSent = 0
                , connection = session.connection
                , onlineCode = session.onlineCode
                , onlineStatus = session.onlineStatus
                , hostRetries = session.hostRetries
                , remoteHostId = session.remoteHostId
                , hostGoneArmed = session.hostGoneArmed
                , hostGoneCheck = session.hostGoneCheck
                }
    in
    ( model, [ Schedule sid 900, Broadcast ] )



-- UPDATE


step : Msg -> Config -> Model -> ( Model, List Effect )
step msg cfg model =
    case msg of
        Scheduled sid ->
            if sid /= model.scheduleId then
                ( model, [] )

            else
                runSchedule cfg model

        Clock dt ->
            tickClock dt cfg model

        HumanTap ->
            humanTap cfg model

        Answer ans ->
            applyAnswer ans cfg model

        Resume auto ->
            resumePlay auto cfg { model | menuOpen = False }

        ClearFx gen ->
            if gen /= model.fxGen then
                ( model, [] )

            else
                ( { model | fxOverlay = Fx.emptyOverlay }, [] )

        AutoKick ->
            autoKick cfg model

        Pause { pauseSeat } ->
            pauseNow pauseSeat model

        PauseMenu { pauseSeat } ->
            let
                ( model1, effects ) =
                    if model.paused then
                        ( { model | menuOpen = True }, [ Focus (Ui.dialogSpec "pause-title").focusId ] )

                    else
                        let
                            ( m2, fx ) =
                                pauseNow pauseSeat model
                        in
                        ( { m2 | menuOpen = True }, Focus (Ui.dialogSpec "pause-title").focusId :: fx )
            in
            ( model1, effects )

        Commit next reschedule ->
            afterMatch cfg model next reschedule

        SwapToggle j ->
            swapToggle j cfg model

        SwapFinish ->
            applyAnswer Match.Done cfg { model | swapSel = Nothing }

        PickTarget idx ->
            applyAnswer (Match.PickFromTarget idx) cfg model

        PlayDrawnCard idx ->
            applyAnswer (Match.PlayDrawn idx) cfg model

        FocusNoOp ->
            ( model, [] )

        MarkSent t ->
            ( { model | lastSent = t }, [] )

        PublishPresence _ ->
            ( model, [] )

        PeerLeaveAfterClosed ->
            ( model, [] )


update : Msg -> Config -> Model -> ( Model, Cmd Msg )
update msg cfg model =
    case msg of
        PublishPresence t ->
            ( model
            , Ports.peerCmd
                (Conn.encodePresence (Conn.trimDisplayName cfg.settings.oname) Conn.Host t)
            )

        PeerLeaveAfterClosed ->
            ( model, Ports.peerCmd Conn.encodeLeave )

        _ ->
            let
                ( model1, effects ) =
                    step msg cfg model
            in
            effectsToCmd cfg model1 effects


effectsToCmd : Config -> Model -> List Effect -> ( Model, Cmd Msg )
effectsToCmd cfg model effects =
    let
        foldEffect e ( mAcc, cmds ) =
            case e of
                Schedule sid ms ->
                    ( mAcc
                    , (Process.sleep (toFloat ms) |> Task.perform (\_ -> Scheduled sid)) :: cmds
                    )

                Media vals ->
                    ( mAcc, Cmd.batch (List.map Ports.mediaCmd vals) :: cmds )

                Focus id ->
                    ( mAcc, Task.attempt (\_ -> FocusNoOp) (Dom.focus id) :: cmds )

                SleepClearFx gen ms ->
                    ( mAcc
                    , (Process.sleep (toFloat ms) |> Task.perform (\_ -> ClearFx gen)) :: cmds
                    )

                Broadcast ->
                    let
                        ( m2, bcmd ) =
                            broadcast cfg mAcc
                    in
                    ( m2, bcmd :: cmds )

        ( finalModel, cmdList ) =
            List.foldl foldEffect ( model, [] ) effects
    in
    ( finalModel, Cmd.batch (List.reverse cmdList) )


broadcast : Config -> Model -> ( Model, Cmd Msg )
broadcast cfg model =
    let
        ( snap, seq1 ) =
            Host.makeSnapshot
                { match = model.match
                , bindings = model.bindings
                , episode = model.episode
                , seq = model.seq
                , tk = Settings.speedToString cfg.settings.tk
                , tLeft = model.tLeft
                , paused = model.paused
                , pauseSeat = model.pauseSeat
                , modal = model.menuOpen || Match.prompt model.match /= Nothing
                , log = model.log
                , afkLeft = model.afkLeft
                , waitSeq = model.waitSeq
                , fx = model.fxq
                , go =
                    if Match.isOver model.match then
                        Just
                            { w = Maybe.withDefault "Nessuno" model.winnerName
                            , rank = List.map .name (Match.seats model.match)
                            , st = ""
                            }

                    else
                        Nothing
                }
    in
    ( { model | seq = seq1, fxq = [] }
    , Cmd.batch
        [ Ports.peerCmd (Host.encodeEmitSt snap)
        , Task.perform (\p -> MarkSent (toFloat (Time.posixToMillis p))) Time.now
        ]
    )


subscriptions : Model -> Sub Msg
subscriptions _ =
    Sub.batch
        [ Browser.Events.onAnimationFrameDelta Clock
        , Time.every 100 (\_ -> Clock 100)
        ]


swapToggle : Int -> Config -> Model -> ( Model, List Effect )
swapToggle j cfg model =
    case model.swapSel of
        Nothing ->
            ( { model | swapSel = Just j }, [] )

        Just a ->
            if a == j then
                ( { model | swapSel = Nothing }, [] )

            else
                applyAnswer (Match.SwapSeats a j) cfg { model | swapSel = Nothing }



-- SCHEDULE / AFTER


autoKick : Config -> Model -> ( Model, List Effect )
autoKick cfg model =
    let
        m =
            model.match

        promptI =
            Maybe.withDefault -1 (Session.promptSeat m)
    in
    if Match.prompt m /= Nothing && not (seatIsCpu m promptI) && cfg.autoForSeat promptI then
        afterMatch cfg model (Match.autoResolve m) True

    else if Match.isWaiting m && cfg.autoForSeat (Match.nextSeat m) then
        afterMatch cfg model (Match.apply Match.Step { m | waiting = False }) True

    else
        ( model, [] )


runSchedule : Config -> Model -> ( Model, List Effect )
runSchedule cfg model =
    let
        m =
            model.match
    in
    if not (Session.canSchedule model.paused (Match.isOver m)) || model.menuOpen then
        ( model, [] )

    else if Match.prompt m /= Nothing then
        let
            seat =
                Maybe.withDefault -1 (Session.promptSeat m)
        in
        if seatIsCpu m seat || cfg.autoForSeat seat then
            afterMatch cfg model (Match.autoStep m) True

        else
            ( { model | afkLeft = Just (toFloat Match.afkMs) }
            , [ Focus (promptFocusId (Match.prompt m)) ]
            )

    else if Session.needsHumanTap (cfg.autoForSeat (Match.nextSeat m)) m then
        ( { model
            | match = Match.beginWait m
            , afkLeft = Just (toFloat Match.afkMs)
            , waitSeq = model.seq + 1
          }
        , [ Broadcast ]
        )

    else
        afterMatch cfg model (Match.apply Match.Step m) True


afterMatch : Config -> Model -> Match -> Bool -> ( Model, List Effect )
afterMatch cfg prevModel m reschedule =
    let
        prev =
            prevModel.match

        over =
            Match.isOver m

        winnerName =
            Match.winner m
                |> Maybe.map (Session.seatName m)

        sid =
            prevModel.scheduleId + 1

        events =
            Fx.diff prev m

        gated =
            Fx.gateSound cfg.settings.sound events

        hold =
            Fx.scheduleHold cfg.settings.tk events

        delay =
            Session.delayMs cfg.settings.speed (Match.phase m) + hold

        overlay =
            Fx.overlayFrom events

        gen =
            if hasOverlayVisual overlay then
                prevModel.fxGen + 1

            else
                prevModel.fxGen

        clearMs =
            overlayClearMs cfg.settings.tk overlay

        hadPrompt =
            Match.prompt prev /= Nothing

        promptGone =
            hadPrompt && Match.prompt m == Nothing

        schedEffects =
            if over || not reschedule || prevModel.paused then
                []

            else
                [ Schedule sid delay ]

        focusEffects =
            if promptGone && not over then
                [ Focus Ui.promptFocusRestore ]

            else
                []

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

        nextOverlay =
            mergeFxOverlay overlay prevModel.fxOverlay

        model1 =
            { prevModel
                | match = m
                , winnerName = winnerName
                , scheduleId = sid
                , afkLeft = Nothing
                , swapSel =
                    if Match.prompt m == Nothing then
                        Nothing

                    else
                        prevModel.swapSel
                , fxOverlay = nextOverlay
                , fxGen = gen
                , slapId = Fx.slapCardId (Just prev) m
                , fxq = prevModel.fxq ++ Host.fxFromLocal gated
            }
    in
    ( model1
    , schedEffects ++ focusEffects ++ mediaEffects ++ clearEffects ++ [ Broadcast ]
    )


humanTap : Config -> Model -> ( Model, List Effect )
humanTap cfg model =
    if model.paused || model.menuOpen || Match.isOver model.match || not (Match.isWaiting model.match) then
        ( model, [] )

    else
        afterMatch cfg
            model
            (Match.apply Match.Step
                (let
                    m =
                        model.match
                 in
                 { m | waiting = False }
                )
            )
            True


applyAnswer : Match.Answer -> Config -> Model -> ( Model, List Effect )
applyAnswer ans cfg model =
    if model.paused || Match.isOver model.match then
        ( model, [] )

    else
        afterMatch cfg model (Match.apply (Match.Answer ans) model.match) True


pauseNow : Int -> Model -> ( Model, List Effect )
pauseNow pauseSeat model =
    if model.paused || Match.isOver model.match then
        ( model, [] )

    else
        ( { model
            | paused = True
            , afkLeft = Just (toFloat Match.afkMs)
            , pauseSeat = pauseSeat
            , log = pushLog "Pausa (max 10 secondi)." model.log
          }
        , [ Broadcast ]
        )


resumePlay : Bool -> Config -> Model -> ( Model, List Effect )
resumePlay auto cfg model =
    if not model.paused then
        ( model, [] )

    else
        let
            base =
                { model | paused = False, menuOpen = False, afkLeft = Nothing, pauseSeat = -1 }

            sid =
                model.scheduleId + 1

            m =
                model.match
        in
        if auto then
            if Match.isWaiting m then
                afterMatch cfg
                    { base | log = pushLog "Pausa finita: si riparte." model.log, scheduleId = sid }
                    (Match.apply Match.Step { m | waiting = False })
                    True

            else if Match.prompt m /= Nothing then
                afterMatch cfg
                    { base | log = pushLog "Pausa finita: si riparte." model.log, scheduleId = sid }
                    (Match.autoStep m)
                    True

            else
                ( { base | scheduleId = sid, log = pushLog "Pausa finita: si riparte." model.log }
                , [ Schedule sid 300, Broadcast ]
                )

        else
            ( { base | scheduleId = sid }
            , [ Schedule sid 300, Broadcast ]
            )


tickClock : Float -> Config -> Model -> ( Model, List Effect )
tickClock dtMs cfg model =
    let
        m =
            model.match
    in
    if Match.isOver m then
        ( model, [] )

    else if model.paused then
        case model.afkLeft of
            Just left ->
                let
                    left1 =
                        left - dtMs
                in
                if left1 <= 0 then
                    resumePlay True cfg model

                else
                    ( { model | afkLeft = Just left1 }, [] )

            Nothing ->
                ( model, [] )

    else
        case model.afkLeft of
            Just left ->
                let
                    left1 =
                        left - dtMs
                in
                if left1 <= 0 then
                    if Match.isWaiting m then
                        afterMatch cfg
                            { model
                                | log =
                                    pushLog
                                        (Session.afkWaitLog (Session.seatName m (Match.nextSeat m)))
                                        model.log
                            }
                            (Match.apply Match.ExpireAfk m)
                            True

                    else if Match.prompt m /= Nothing then
                        let
                            nm =
                                Session.promptSeat m
                                    |> Maybe.map (Session.seatName m)
                                    |> Maybe.withDefault "Qualcuno"
                        in
                        afterMatch cfg
                            { model | log = pushLog (Session.afkPromptLog nm) model.log }
                            (Match.apply Match.ExpireAfk m)
                            True

                    else
                        ( { model | afkLeft = Nothing }, [] )

                else
                    ( { model | afkLeft = Just left1 }, [] )

            Nothing ->
                if Match.timerExpired m || Match.phase m /= Match.Play || model.menuOpen then
                    ( model, [] )

                else
                    let
                        t1 =
                            model.tLeft - dtMs / 1000
                    in
                    if t1 <= 0 then
                        afterMatch cfg
                            { model | tLeft = 0, log = pushLog "Tempo scaduto!" model.log }
                            (Match.apply Match.ExpireTimer m)
                            True

                    else
                        ( { model | tLeft = t1 }, [] )



-- HELPERS


seatIsCpu : Match -> Int -> Bool
seatIsCpu m i =
    Match.seats m
        |> List.drop i
        |> List.head
        |> Maybe.map .cpu
        |> Maybe.withDefault True


pushLog : String -> List String -> List String
pushLog line log =
    List.take 30 (line :: log)


promptFocusId : Maybe Prompt -> String
promptFocusId prompt =
    case prompt of
        Just (Swap _) ->
            (Ui.dialogSpec "prompt-swap-title").focusId

        _ ->
            (Ui.dialogSpec "prompt-rg-title").focusId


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
    let
        m =
            model.match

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
            , button [ Attr.type_ "button", Attr.id "pause", Attr.class "ic", Attr.attribute "aria-label" "Pausa e menu", Events.onClick (cfg.toMsg (PauseMenu { pauseSeat = me })) ] [ text "II" ]
            ]
        , div [ Attr.id "felt", Attr.class "felt" ]
            (List.indexedMap (seatChip cfg model n me turn) seats
                ++ [ div [ Attr.class "mid" ]
                        [ div [ Attr.id "pile", Attr.class "pile" ]
                            (if List.isEmpty topCards then
                                [ div [ Attr.class "empty" ] [ text "mazzo\nvuoto" ] ]

                             else
                                List.indexedMap (\i c -> Shared.viewCard model.slapId c i) topCards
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
            (List.map (\line -> li [] [ text line ]) model.log)
        , button
            [ Attr.type_ "button"
            , Attr.id "act"
            , Attr.class "act"
            , Attr.disabled (not waiting || model.paused)
            , Events.onClick (cfg.toMsg HumanTap)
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
                    Shared.afkCountdownBar model.afkLeft

                  else
                    text ""
                ]
            ]
        , Shared.fxOverlays fxChrome cfg.motionMsg
        , promptOverlay cfg model
        , if model.menuOpen then
            pauseOverlay cfg model

          else
            text ""
        ]


actTitle : Match -> Bool -> String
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


actSubtitle : Match -> String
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



afkSeatIndex : Model -> Match -> Maybe Int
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


seatChip : ViewConfig msg -> Model -> Int -> Int -> Int -> Int -> Match.Seat -> Html msg
seatChip cfg model n me turn i seat =
    let
        m =
            model.match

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
            afkSeatIndex model m == Just i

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
                    Shared.afkCountdownBar model.afkLeft

                  else
                    text ""
                ]
            ]
        ]


promptOverlay : ViewConfig msg -> Model -> Html msg
promptOverlay cfg model =
    let
        m =
            model.match
    in
    case Match.prompt m of
        Nothing ->
            text ""

        Just prompt ->
            let
                seat =
                    Maybe.withDefault -1 (Session.promptSeat m)

                human =
                    not (seatIsCpu m seat) && not (cfg.autoForSeat seat)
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
                            [ div (Shared.dialogAttrs cfg.motion cfg.motionMsg d)
                                [ Shared.dialogTitle d "Carta Regolamento"
                                , Shared.afkModalBar model.afkLeft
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
                                                                , Events.onClick (cfg.toMsg (PickTarget idx))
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
                                                            , Events.onClick (cfg.toMsg (PlayDrawnCard idx))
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
                            [ div (Shared.dialogAttrs cfg.motion cfg.motionMsg d)
                                [ Shared.dialogTitle d "Jack Rosso"
                                , Shared.afkModalBar model.afkLeft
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
                                                , Events.onClick (cfg.toMsg (SwapToggle j))
                                                ]
                                                [ span [] [ text nm ]
                                                , b [] [ text (String.fromInt count) ]
                                                ]
                                        )
                                        sp.eligible
                                    )
                                , button [ Attr.type_ "button", Attr.class "big", Events.onClick (cfg.toMsg SwapFinish) ] [ text "Fatto" ]
                                ]
                            ]


pauseOverlay : ViewConfig msg -> Model -> Html msg
pauseOverlay cfg model =
    let
        d =
            Ui.dialogSpec "pause-title"
    in
    div [ Attr.class "ov" ]
        [ div (Shared.dialogAttrs cfg.motion cfg.motionMsg d)
            [ Shared.dialogTitle d "Pausa"
            , Shared.afkModalBar model.afkLeft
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
                [ button [ Attr.type_ "button", Attr.class "big", Events.onClick (cfg.toMsg (Resume False)) ] [ text "Riprendi" ]
                , button
                    [ Attr.type_ "button"
                    , Attr.class "ghost"
                    , Events.onClick cfg.leaveTable
                    ]
                    [ text "Esci dalla partita" ]
                ]
            ]
        ]

