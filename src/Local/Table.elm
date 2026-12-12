module Local.Table exposing
    ( Config
    , Effect(..)
    , Msg(..)
    , State
    , begin
    , emptyState
    , update
    )

{-| Local Table TEA seam: Match + State in → Match + State + Effects out.
Main maps Effects to Cmd and keeps App FSM SoT via enterLocal / syncMatch.
-}

import Domain.Match as Match exposing (Match, Prompt(..))
import Json.Encode as Encode
import Local.Fx as Fx
import Local.Settings exposing (Settings, Speed(..))
import Local.Session as Session
import Local.Ui as Ui


type alias State =
    { paused : Bool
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
    }


type alias Config =
    { settings : Settings
    , menuOpen : Bool
    , seed : Int
    , scheduleId : Int
    , fxGen : Int
    , autoForSeat : Int -> Bool
    }


type Msg
    = Scheduled Int
    | Clock Float
    | HumanTap
    | Answer Match.Answer
    | Resume Bool
    | ClearFx Int
    | AutoKick


type Effect
    = Schedule Int Int
    | Media (List Encode.Value)
    | Focus String
    | SleepClearFx Int Int


emptyState : State
emptyState =
    { paused = False
    , tLeft = 0
    , scheduleId = 0
    , afkLeft = Nothing
    , winnerName = Nothing
    , fxOverlay = Fx.emptyOverlay
    , fxGen = 0
    , slapId = Nothing
    , log = []
    , swapSel = Nothing
    , seed = 1
    }



-- BEGIN


begin : Config -> ( Match, State, List Effect )
begin cfg =
    let
        players =
            cfg.settings.players

        n =
            List.length players

        seed1 =
            modBy 2147483647 (cfg.seed * 1103515245 + 12345)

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
                , minSeconds = cfg.settings.min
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
            cfg.scheduleId + 1

        st =
            { paused = False
            , tLeft = toFloat (Match.timerSet m0)
            , scheduleId = sid
            , afkLeft = Nothing
            , winnerName = Nothing
            , fxOverlay = Fx.emptyOverlay
            , fxGen = cfg.fxGen
            , slapId = Nothing
            , log = logs
            , swapSel = Nothing
            , seed = seed1
            }
    in
    ( m0, st, [ Schedule sid 900 ] )



-- UPDATE


update : Msg -> Config -> Match -> State -> ( Match, State, List Effect )
update msg cfg m st =
    case msg of
        Scheduled sid ->
            if sid /= st.scheduleId then
                ( m, st, [] )

            else
                runSchedule cfg m st

        Clock dt ->
            tickClock dt cfg m st

        HumanTap ->
            humanTap cfg m st

        Answer ans ->
            applyAnswer ans cfg m st

        Resume auto ->
            resumePlay auto cfg m st

        ClearFx gen ->
            if gen /= st.fxGen then
                ( m, st, [] )

            else
                ( m, { st | fxOverlay = Fx.emptyOverlay }, [] )

        AutoKick ->
            autoKick cfg m st



-- SCHEDULE / AFTER


autoKick : Config -> Match -> State -> ( Match, State, List Effect )
autoKick cfg m st =
    let
        promptI =
            Maybe.withDefault -1 (Session.promptSeat m)
    in
    if Match.prompt m /= Nothing && not (seatIsCpu m promptI) && cfg.autoForSeat promptI then
        afterMatch cfg m st (Match.autoResolve m) True

    else if Match.isWaiting m && cfg.autoForSeat (Match.nextSeat m) then
        afterMatch cfg m st (Match.apply Match.Step { m | waiting = False }) True

    else
        ( m, st, [] )


runSchedule : Config -> Match -> State -> ( Match, State, List Effect )
runSchedule cfg m st =
    if not (Session.canSchedule st.paused (Match.isOver m)) || cfg.menuOpen then
        ( m, st, [] )

    else if Match.prompt m /= Nothing then
        let
            seat =
                Maybe.withDefault -1 (Session.promptSeat m)
        in
        if seatIsCpu m seat || cfg.autoForSeat seat then
            afterMatch cfg m st (Match.autoStep m) True

        else
            ( m
            , { st | afkLeft = Just (toFloat Match.afkMs) }
            , [ Focus (promptFocusId (Match.prompt m)) ]
            )

    else if Session.needsHumanTap (cfg.autoForSeat (Match.nextSeat m)) m then
        ( Match.beginWait m
        , { st | afkLeft = Just (toFloat Match.afkMs) }
        , []
        )

    else
        afterMatch cfg m st (Match.apply Match.Step m) True


afterMatch : Config -> Match -> State -> Match -> Bool -> ( Match, State, List Effect )
afterMatch cfg prev st m reschedule =
    let
        over =
            Match.isOver m

        winnerName =
            Match.winner m
                |> Maybe.map (Session.seatName m)

        sid =
            st.scheduleId + 1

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
                st.fxGen + 1

            else
                st.fxGen

        clearMs =
            overlayClearMs cfg.settings.tk overlay

        hadPrompt =
            Match.prompt prev /= Nothing

        promptGone =
            hadPrompt && Match.prompt m == Nothing

        schedEffects =
            if over || not reschedule || st.paused then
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
            mergeFxOverlay overlay st.fxOverlay

        st1 =
            { st
                | winnerName = winnerName
                , scheduleId = sid
                , afkLeft = Nothing
                , swapSel =
                    if Match.prompt m == Nothing then
                        Nothing

                    else
                        st.swapSel
                , fxOverlay = nextOverlay
                , fxGen = gen
                , slapId = Fx.slapCardId (Just prev) m
            }
    in
    ( m
    , st1
    , schedEffects ++ focusEffects ++ mediaEffects ++ clearEffects
    )


humanTap : Config -> Match -> State -> ( Match, State, List Effect )
humanTap cfg m st =
    if st.paused || cfg.menuOpen || Match.isOver m || not (Match.isWaiting m) then
        ( m, st, [] )

    else
        afterMatch cfg m st (Match.apply Match.Step { m | waiting = False }) True


applyAnswer : Match.Answer -> Config -> Match -> State -> ( Match, State, List Effect )
applyAnswer ans cfg m st =
    if st.paused || Match.isOver m then
        ( m, st, [] )

    else
        afterMatch cfg m st (Match.apply (Match.Answer ans) m) True


resumePlay : Bool -> Config -> Match -> State -> ( Match, State, List Effect )
resumePlay auto cfg m st =
    if not st.paused then
        ( m, st, [] )

    else
        let
            base =
                { st | paused = False, afkLeft = Nothing }

            sid =
                st.scheduleId + 1
        in
        if auto then
            if Match.isWaiting m then
                afterMatch cfg
                    m
                    { base | log = pushLog "Pausa finita: si riparte." st.log, scheduleId = sid }
                    (Match.apply Match.Step { m | waiting = False })
                    True

            else if Match.prompt m /= Nothing then
                afterMatch cfg
                    m
                    { base | log = pushLog "Pausa finita: si riparte." st.log, scheduleId = sid }
                    (Match.autoStep m)
                    True

            else
                ( m
                , { base | scheduleId = sid, log = pushLog "Pausa finita: si riparte." st.log }
                , [ Schedule sid 300 ]
                )

        else
            ( m
            , { base | scheduleId = sid }
            , [ Schedule sid 300 ]
            )


tickClock : Float -> Config -> Match -> State -> ( Match, State, List Effect )
tickClock dtMs cfg m st =
    if Match.isOver m then
        ( m, st, [] )

    else if st.paused then
        case st.afkLeft of
            Just left ->
                let
                    left1 =
                        left - dtMs
                in
                if left1 <= 0 then
                    resumePlay True cfg m st

                else
                    ( m, { st | afkLeft = Just left1 }, [] )

            Nothing ->
                ( m, st, [] )

    else
        case st.afkLeft of
            Just left ->
                let
                    left1 =
                        left - dtMs
                in
                if left1 <= 0 then
                    if Match.isWaiting m then
                        afterMatch cfg
                            m
                            { st
                                | log =
                                    pushLog
                                        (Session.afkWaitLog (Session.seatName m (Match.nextSeat m)))
                                        st.log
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
                            m
                            { st | log = pushLog (Session.afkPromptLog nm) st.log }
                            (Match.apply Match.ExpireAfk m)
                            True

                    else
                        ( m, { st | afkLeft = Nothing }, [] )

                else
                    ( m, { st | afkLeft = Just left1 }, [] )

            Nothing ->
                if Match.timerExpired m || Match.phase m /= Match.Play || cfg.menuOpen then
                    ( m, st, [] )

                else
                    let
                        t1 =
                            st.tLeft - dtMs / 1000
                    in
                    if t1 <= 0 then
                        afterMatch cfg
                            m
                            { st | tLeft = 0, log = pushLog "Tempo scaduto!" st.log }
                            (Match.apply Match.ExpireTimer m)
                            True

                    else
                        ( m, { st | tLeft = t1 }, [] )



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
