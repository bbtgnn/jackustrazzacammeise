module Page.Table.Felt.FromSnapshot exposing (fromSnapshot)

{-| Project Snapshot + guest chrome into felt State.
-}

import Copy
import Fx.Overlay exposing (Overlay)
import Online.GuestMirror as Guest
import Online.Protocol as Protocol
import Page.Table.Felt.Chrome as Chrome exposing (PauseChrome(..), PromptChrome(..), SeatChip, SnapshotChrome, State, takeAt)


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
            Copy.formatTimer (floor chrome.displayTl)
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


seatFromSnapshot : Protocol.Snapshot -> Int -> Int -> String -> Int -> Protocol.SeatView -> Overlay -> SeatChip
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


cardFromArr : Protocol.CardArr -> Chrome.CardFace
cardFromArr c =
    { id = c.id, rank = c.r, suit = c.suit, special = c.sp }
