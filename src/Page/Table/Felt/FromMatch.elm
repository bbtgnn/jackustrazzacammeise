module Page.Table.Felt.FromMatch exposing (fromMatch)

{-| Project Match + host/local chrome into felt State.
-}

import Copy
import Domain.Match as Match exposing (Match)
import Domain.Match.Types exposing (Mode(..), Prompt(..), RegStage(..))
import Fx.Overlay exposing (Overlay)
import Page.Table.Felt.Chrome as Chrome exposing (MatchChrome, PromptChrome(..), SeatChip, State, takeAt)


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
            Copy.claimBanner m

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
            Copy.formatTimer (floor chrome.tLeft)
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
            Chrome.HostLocalPause

        else
            Chrome.NoPause
    , netNote = Nothing
    , swapSel = chrome.swapSel
    }


seatFromMatch : Match -> Int -> Int -> Match.Seat -> Maybe Int -> Bool -> Overlay -> SeatChip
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
                Match.promptSeat m


matchActTitle : Match -> Bool -> String
matchActTitle m waiting =
    if Match.isOver m then
        "Partita finita"

    else if waiting then
        "Tocca a " ++ Copy.seatName m (Match.nextSeat m)

    else
        case Match.mode m of
            Timing ->
                "Scarto del timer"

            Jacking ->
                "Scarti del Jack Rosso"

            Playing ->
                "Turno di " ++ Copy.seatName m (Match.nextSeat m)

            Prompting _ ->
                "Turno di " ++ Copy.seatName m (Match.nextSeat m)


matchActSubtitle : Match -> String
matchActSubtitle m =
    let
        i =
            Match.nextSeat m

        cpu =
            Match.seatIsCpu m i
    in
    if Match.isPrompting m then
        "Si aspetta una scelta…"

    else if cpu then
        "Gioca la CPU…"

    else
        "Aspettiamo che scarti…"


matchPrompt : MatchChrome -> Maybe PromptChrome
matchPrompt chrome =
    let
        m =
            chrome.match
    in
    case Match.mode m of
        Prompting prompt ->
            let
                seat =
                    Maybe.withDefault -1 (Match.promptSeat m)

                human =
                    not (Match.seatIsCpu m seat) && not (chrome.autoForSeat seat)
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
                                        { targetName = Copy.seatName m t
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
                                                    , Copy.seatName m drawn.from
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
                                            , name = Copy.seatName m j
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


cardFromMatch : Match.Card -> Chrome.CardFace
cardFromMatch c =
    { id = c.id, rank = c.rank, suit = c.suit, special = c.special }
