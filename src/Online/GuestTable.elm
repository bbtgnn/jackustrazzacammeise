module Online.GuestTable exposing
    ( ApplyOut(..)
    , Config
    , Effect(..)
    , Msg(..)
    , State
    , apply
    , emptyState
    , update
    )

{-| Guest Table TEA seam: Snapshot apply + chrome State → State + Effects.
Main maps EmitAct/Media to ports; Guest never mutates Match.
-}

import Json.Encode as Encode
import Local.Fx as Fx
import Local.Settings exposing (Settings, Speed(..))
import Online.Guest as Guest
import Online.Protocol as Protocol


type alias State =
    { fxOverlay : Fx.Overlay
    , fxGen : Int
    , slapId : Maybe Int
    , winnerName : Maybe String
    , paused : Bool
    , swapSel : Maybe Int
    , log : List String
    , tLeft : Float
    }


type alias Config =
    { settings : Settings
    , menuOpen : Bool
    , me : Maybe String
    }


type Msg
    = Clock Float
    | HumanTap
    | ClearFx Int
    | Apply Protocol.Snapshot


type Effect
    = Media (List Encode.Value)
    | SleepClearFx Int Int
    | EmitAct Protocol.Action
    | Focus String


type ApplyOut
    = Applied Guest.GuestState State (List Effect)
    | Closed
    | Ignored
    | Invalid


emptyState : State
emptyState =
    { fxOverlay = Fx.emptyOverlay
    , fxGen = 0
    , slapId = Nothing
    , winnerName = Nothing
    , paused = False
    , swapSel = Nothing
    , log = []
    , tLeft = 0
    }



-- APPLY


apply : Protocol.Snapshot -> Config -> Guest.GuestState -> State -> ApplyOut
apply snap cfg g st =
    case Guest.applySt snap g of
        Guest.Closed ->
            Closed

        Guest.Ignored ->
            Ignored

        Guest.Invalid ->
            Invalid

        Guest.Accepted g1 ->
            let
                ( st1, effects ) =
                    foldAccepted snap cfg st
            in
            Applied g1 st1 effects



-- UPDATE


update : Msg -> Config -> Guest.GuestState -> State -> ( Guest.GuestState, State, List Effect )
update msg cfg g st =
    case msg of
        Apply snap ->
            case apply snap cfg g st of
                Applied g1 st1 effects ->
                    ( g1, st1, effects )

                Closed ->
                    ( g, st, [] )

                Ignored ->
                    ( g, st, [] )

                Invalid ->
                    ( g, st, [] )

        Clock dtMs ->
            let
                g1 =
                    Guest.tickDisplayTl (dtMs / 1000) g
            in
            ( g1, { st | tLeft = g1.displayTl }, [] )

        HumanTap ->
            humanTap cfg g st

        ClearFx gen ->
            if gen /= st.fxGen then
                ( g, st, [] )

            else
                ( g, { st | fxOverlay = Fx.emptyOverlay }, [] )


humanTap : Config -> Guest.GuestState -> State -> ( Guest.GuestState, State, List Effect )
humanTap cfg g st =
    case ( g.snap, cfg.me ) of
        ( Just snap, Just meId ) ->
            if cfg.menuOpen || snap.ov || snap.pa || snap.w < 0 || not (Guest.mine meId snap.w snap) then
                ( g, st, [] )

            else
                ( g, st, [ EmitAct (Protocol.Tap snap.s) ] )

        _ ->
            ( g, st, [] )


foldAccepted : Protocol.Snapshot -> Config -> State -> ( State, List Effect )
foldAccepted snap cfg st =
    let
        localFx =
            fxFromProtocol snap.fx

        gated =
            Fx.gateSound cfg.settings.sound localFx

        overlay =
            Fx.overlayFrom localFx

        gen =
            if hasOverlayVisual overlay then
                st.fxGen + 1

            else
                st.fxGen

        clearMs =
            overlayClearMs cfg.settings.tk overlay

        nextOverlay =
            mergeFxOverlay overlay st.fxOverlay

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
                    st.winnerName

        slapId =
            snap.top
                |> List.reverse
                |> List.head
                |> Maybe.map .id

        st1 =
            { st
                | paused = snap.pa
                , swapSel =
                    if snap.pr == Nothing then
                        Nothing

                    else
                        st.swapSel
                , winnerName = winnerName
                , log = snap.lg
                , tLeft = snap.tl
                , fxOverlay = nextOverlay
                , fxGen = gen
                , slapId = slapId
            }
    in
    ( st1, mediaEffects ++ clearEffects )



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
