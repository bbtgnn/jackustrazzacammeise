module Online.Snapshot exposing
    ( SnapshotInput
    , makeSnapshot
    )

{-| Match→Snapshot projection: Host-authored `st` view from Match + table chrome.
Wire encode/decode/trim stay in Online.Protocol; emit wrappers stay in Online.Host.
-}

import Domain.Match as Match exposing (Match)
import Local.Session as Session
import Online.Protocol as Protocol exposing (FxEvent, Snapshot)



-- TYPES


{-| Chrome + Match inputs for one Snapshot. `bindings` is Host.Binding-shaped
(`{ peer, away, auto }`); only `peer`/`auto` feed the seat projection.
-}
type alias SnapshotInput =
    { match : Match
    , bindings : List { peer : Maybe String, away : Bool, auto : Bool }
    , episode : String
    , seq : Int
    , tk : String
    , tLeft : Float
    , paused : Bool
    , pauseSeat : Int
    , modal : Bool
    , log : List String
    , afkLeft : Maybe Float
    , waitSeq : Int
    , fx : List FxEvent
    , go : Maybe Protocol.GoView
    }



-- PROJECTION


makeSnapshot : SnapshotInput -> ( Snapshot, Int )
makeSnapshot inp =
    let
        m =
            inp.match

        seq1 =
            inp.seq + 1

        seats =
            Match.seats m

        turn =
            turnOf m

        waiting =
            Match.isWaiting m

        snap : Snapshot
        snap =
            { closed = False
            , e = inp.episode
            , s = seq1
            , tk = inp.tk
            , pl =
                List.map2
                    (\b seat ->
                        { n = seat.name
                        , c =
                            if seat.alive then
                                List.length seat.deck

                            else
                                -1
                        , cpu = seat.cpu
                        , pe = b.peer
                        , au = b.auto && not seat.cpu
                        }
                    )
                    inp.bindings
                    seats
            , top =
                Match.center m
                    |> List.reverse
                    |> List.take 5
                    |> List.reverse
                    |> List.map cardArr
            , cn = List.length (Match.center m)
            , bu = Match.burned m
            , cl = Session.claimBanner m
            , hot =
                Match.claim m
                    /= Nothing
                    || Match.pendOwner m
                    /= Nothing
                    || not (Match.isPlaying m)
                    || Match.timerExpired m
            , bd = seatBadges m seats
            , lg = List.take 3 inp.log
            , tu = turn
            , w =
                if waiting then
                    Match.nextSeat m

                else
                    -1
            , ws = waitSub m
            , tl = max 0 inp.tLeft
            , x = Match.discardX m
            , te = Match.timerExpired m
            , ph = phaseStr (Match.phase m)
            , ov = Match.isOver m
            , pa = inp.paused
            , pz =
                if inp.paused && inp.pauseSeat >= 0 then
                    Session.seatName m inp.pauseSeat

                else
                    ""
            , pi =
                if inp.paused then
                    inp.pauseSeat

                else
                    -1
            , md = inp.modal
            , pr =
                case Match.mode m of
                    Match.Prompting p ->
                        Just (promptView m p)

                    _ ->
                        Nothing
            , cd = countdownView inp
            , go = inp.go
            , fx = inp.fx
            }
    in
    ( snap, seq1 )



-- INTERNAL


cardArr : Match.Card -> Protocol.CardArr
cardArr c =
    { id = c.id, r = c.rank, suit = c.suit, sp = c.special }


phaseStr : Match.Phase -> String
phaseStr ph =
    case ph of
        Match.Play ->
            "play"

        Match.Jack ->
            "jack"

        Match.Timer ->
            "timer"


turnOf : Match -> Int
turnOf m =
    -- Jack/Timer queue heads stay internal; Snapshot turn falls back to next
    Match.nextSeat m


waitSub : Match -> String
waitSub m =
    if not (Match.isWaiting m) then
        ""

    else
        case Match.claim m of
            Just c ->
                if c.owner /= Match.nextSeat m then
                    "Paghi " ++ claimName c.kind ++ " di " ++ Session.seatName m c.owner

                else
                    ""

            Nothing ->
                ""


claimName : String -> String
claimName k =
    case k of
        "A" ->
            "l'Asso"

        "2" ->
            "il Due"

        "3" ->
            "il Tre"

        "K" ->
            "il K"

        _ ->
            k


seatBadges : Match -> List Match.Seat -> List String
seatBadges m seats =
    List.indexedMap
        (\i _ ->
            if Match.pendOwner m == Just i then
                "prende"

            else
                case Match.claim m of
                    Just c ->
                        if c.owner == i then
                            claimBadge c.kind

                        else
                            ""

                    Nothing ->
                        ""
        )
        seats


claimBadge : String -> String
claimBadge k =
    case k of
        "A" ->
            "Asso"

        "2" ->
            "Due"

        "3" ->
            "Tre"

        "K" ->
            "K"

        _ ->
            k


promptView : Match -> Match.Prompt -> Protocol.PromptView
promptView m pr =
    case pr of
        Match.Swap sp ->
            Protocol.PromptSwap
                { seat = sp.seat
                , el = sp.eligible
                , ex = List.map (Session.seatName m) sp.exempt
                }

        Match.Regolamento r ->
            let
                stage =
                    case r.stage of
                        Match.Pick ->
                            "pick"

                        Match.RegPlay ->
                            "play"

                base =
                    { seat = r.seat
                    , kk = r.kk
                    , stage = stage
                    , tn = Nothing
                    , tc = Nothing
                    , left = Nothing
                    , got = Nothing
                    , ti = Nothing
                    , nt = Nothing
                    , cards = []
                    , ord = []
                    }
            in
            case r.stage of
                Match.Pick ->
                    let
                        t =
                            List.drop r.ti r.targets |> List.head |> Maybe.withDefault -1

                        tSeat =
                            Match.seats m |> List.drop t |> List.head
                    in
                    Protocol.PromptReg
                        { base
                            | tn = Just (Session.seatName m t)
                            , tc = Just (Maybe.map (List.length << .deck) tSeat |> Maybe.withDefault 0)
                            , left = Just r.left
                            , got = Just (List.length r.drawn)
                            , ti = Just r.ti
                            , nt = Just (List.length r.targets)
                        }

                Match.RegPlay ->
                    Protocol.PromptReg
                        { base
                            | cards =
                                List.map
                                    (\d ->
                                        ( cardArr d.card, Session.seatName m d.from )
                                    )
                                    r.drawn
                        }


countdownView : SnapshotInput -> Maybe Protocol.Countdown
countdownView inp =
    if Match.isOver inp.match then
        Nothing

    else if inp.paused then
        Just
            { k = "z" ++ String.fromInt inp.pauseSeat
            , ms = Maybe.withDefault 0 inp.afkLeft
            , s = -1
            }

    else if Match.isWaiting inp.match then
        Just
            { k = "w" ++ String.fromInt inp.waitSeq
            , ms = Maybe.withDefault 0 inp.afkLeft
            , s = Match.nextSeat inp.match
            }

    else
        case Session.promptSeat inp.match of
            Just seat ->
                Just
                    { k = "p" ++ String.fromInt seat
                    , ms = Maybe.withDefault 0 inp.afkLeft
                    , s = seat
                    }

            Nothing ->
                Nothing
