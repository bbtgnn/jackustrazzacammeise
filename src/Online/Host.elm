module Online.Host exposing
    ( Binding
    , HostIntent(..)
    , HostState
    , LeaveOut
    , SeatPlan
    , SnapshotInput
    , bindingsFromPlans
    , decodeActMsg
    , decodePeersDelta
    , encodeClosedSt
    , encodeEmitSt
    , fxFromLocal
    , init
    , interpretAct
    , lobbySeatPlans
    , makeSnapshot
    , rematchPlans
    , seatBack
    , seatForPeer
    , seatLeft
    , uniqNames
    )

{-| Host-authoritative online Table helpers.
Seam 3: peer id + away live outside Domain.Match.Seat.
-}

import Domain.Match as Match exposing (Match)
import Json.Decode as Decode exposing (Decoder)
import Json.Encode as Encode
import Local.Fx as Fx
import Local.Session as Session
import Online.Connection as Conn
import Online.Protocol as Protocol exposing (Action(..), FxEvent(..), Snapshot)



-- TYPES


type alias Binding =
    { peer : Maybe String
    , away : Bool
    , auto : Bool
    }


type alias SeatPlan =
    { name : String
    , cpu : Bool
    , peer : Maybe String
    }


type alias LeaveOut =
    { seat : Int
    , bindings : List Binding
    , match : Match
    , resolvePrompt : Bool
    , clearWait : Bool
    , log : String
    }


type HostIntent
    = Ignore
    | DoTap
    | DoAnswer Match.Answer
    | DoPause
    | DoResume
    | DoAuto Bool


type alias ActCtx =
    { seat : Int
    , waiting : Bool
    , next : Int
    , waitSeq : Int
    , promptSeat : Maybe Int
    }


type alias SnapshotInput =
    { match : Match
    , bindings : List Binding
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


type alias HostState =
    { bindings : List Binding
    , cpuFill : Int
    , episode : String
    , seq : Int
    , waitSeq : Int
    , pauseSeat : Int
    , lastSent : Float
    , fxq : List FxEvent
    }


init : HostState
init =
    { bindings = []
    , cpuFill = 0
    , episode = ""
    , seq = 0
    , waitSeq = 0
    , pauseSeat = -1
    , lastSent = 0
    , fxq = []
    }



-- BINDINGS / LEAVE-REJOIN


bindingsFromPlans : List SeatPlan -> List Binding
bindingsFromPlans plans =
    List.map
        (\p ->
            { peer = p.peer
            , away = False
            , auto = False
            }
        )
        plans


seatForPeer : String -> List Binding -> Match -> Maybe Int
seatForPeer peerId bindings m =
    List.map2 Tuple.pair bindings (Match.seats m)
        |> List.indexedMap
            (\i ( b, seat ) ->
                if b.peer == Just peerId && not seat.cpu then
                    Just i

                else
                    Nothing
            )
        |> List.filterMap identity
        |> List.head


seatLeft : String -> List Binding -> Match -> Maybe LeaveOut
seatLeft peerId bindings m =
    case seatForPeer peerId bindings m of
        Nothing ->
            Nothing

        Just i ->
            let
                seat =
                    Match.seats m |> List.drop i |> List.head

                name =
                    Maybe.map .name seat |> Maybe.withDefault ("#" ++ String.fromInt i)

                m1 =
                    setSeatCpu i True m

                bindings1 =
                    updateBinding i (\b -> { b | away = True }) bindings

                resolvePrompt =
                    Session.promptSeat m1 == Just i

                clearWait =
                    Match.isWaiting m1 && Match.nextSeat m1 == i
            in
            Just
                { seat = i
                , bindings = bindings1
                , match = m1
                , resolvePrompt = resolvePrompt
                , clearWait = clearWait
                , log = name ++ " è uscito: al suo posto gioca la CPU."
                }


seatBack :
    { peer : String, name : String, sameTab : Bool }
    -> List Binding
    -> Match
    -> Maybe { seat : Int, bindings : List Binding, match : Match }
seatBack info bindings m =
    if info.sameTab then
        Nothing

    else
        let
            nm =
                String.trim info.name |> String.left 12
        in
        if nm == "" then
            Nothing

        else
            findAwaySeat nm bindings (Match.seats m)
                |> Maybe.map
                    (\i ->
                        { seat = i
                        , bindings =
                            updateBinding i
                                (\b -> { b | peer = Just info.peer, away = False })
                                bindings
                        , match = setSeatCpu i False m
                        }
                    )


findAwaySeat : String -> List Binding -> List Match.Seat -> Maybe Int
findAwaySeat nm bindings seats =
    List.map2 Tuple.pair bindings seats
        |> List.indexedMap
            (\i ( b, seat ) ->
                if b.away && String.startsWith nm seat.name then
                    Just i

                else
                    Nothing
            )
        |> List.filterMap identity
        |> List.head


setSeatCpu : Int -> Bool -> Match -> Match
setSeatCpu i cpu m =
    { m
        | seats =
            List.indexedMap
                (\j s ->
                    if j == i then
                        { s | cpu = cpu }

                    else
                        s
                )
                m.seats
    }


updateBinding : Int -> (Binding -> Binding) -> List Binding -> List Binding
updateBinding i f bindings =
    List.indexedMap
        (\j b ->
            if j == i then
                f b

            else
                b
        )
        bindings



-- ACT


interpretAct : Action -> ActCtx -> HostIntent
interpretAct action ctx =
    case action of
        Hi ->
            Ignore

        Tap seq ->
            if ctx.waiting && ctx.next == ctx.seat && seq >= ctx.waitSeq then
                DoTap

            else
                Ignore

        Pick p ->
            answerIfPrompt ctx (Match.PickFromTarget p)

        Reg x ->
            answerIfPrompt ctx (Match.PlayDrawn x)

        Swap a b ->
            answerIfPrompt ctx (Match.SwapSeats a b)

        Done ->
            answerIfPrompt ctx Match.Done

        Pause ->
            DoPause

        Resume ->
            DoResume

        Auto on ->
            DoAuto on

        Ord _ ->
            Ignore

        OrdReset ->
            Ignore


answerIfPrompt : ActCtx -> Match.Answer -> HostIntent
answerIfPrompt ctx ans =
    if ctx.promptSeat == Just ctx.seat then
        DoAnswer ans

    else
        Ignore


decodeActMsg : Decoder { peer : String, action : Action }
decodeActMsg =
    Decode.map2 (\peer action -> { peer = peer, action = action })
        (Decode.field "peer" Decode.string)
        (Decode.field "data" Protocol.decodeAction)


type alias PeersDelta =
    { peers : List Conn.PeerInfo
    , left : List String
    , rejoining : List { peer : String, name : String, sameTab : Bool }
    }


decodePeersDelta : Decoder PeersDelta
decodePeersDelta =
    Decode.map3
        (\peers left rejoining -> { peers = peers, left = left, rejoining = rejoining })
        (Decode.field "peers" (Decode.list decodePeerInfo))
        (Decode.oneOf
            [ Decode.field "left" (Decode.list (Decode.field "peer" Decode.string))
            , Decode.succeed []
            ]
        )
        (Decode.map2 (++)
            (Decode.oneOf [ Decode.field "joined" (Decode.list decodeRejoin), Decode.succeed [] ])
            (Decode.oneOf [ Decode.field "updated" (Decode.list decodeRejoin), Decode.succeed [] ])
        )


decodePeerInfo : Decoder Conn.PeerInfo
decodePeerInfo =
    Decode.map5 Conn.PeerInfo
        (Decode.field "peer" Decode.string)
        (Decode.oneOf
            [ Decode.at [ "presence", "name" ] Decode.string
            , Decode.succeed ""
            ]
        )
        (Decode.maybe (Decode.at [ "presence", "role" ] Decode.string))
        (Decode.oneOf [ Decode.field "sameTab" Decode.bool, Decode.succeed False ])
        (Decode.oneOf
            [ Decode.at [ "presence", "t" ] Decode.float
            , Decode.succeed 0
            ]
        )


decodeRejoin : Decoder { peer : String, name : String, sameTab : Bool }
decodeRejoin =
    Decode.map3
        (\peer name sameTab -> { peer = peer, name = name, sameTab = sameTab })
        (Decode.field "peer" Decode.string)
        (Decode.oneOf
            [ Decode.at [ "presence", "name" ] Decode.string
            , Decode.succeed ""
            ]
        )
        (Decode.oneOf [ Decode.field "sameTab" Decode.bool, Decode.succeed False ])



-- LOBBY / REMATCH


lobbySeatPlans :
    { me : Maybe String
    , myName : String
    , peers : List Conn.PeerInfo
    , cpuCount : Int
    , cpuNames : List String
    }
    -> List SeatPlan
lobbySeatPlans cfg =
    let
        fromPeers =
            cfg.peers
                |> List.take 10
                |> List.map
                    (\p ->
                        { name = String.trim p.name |> String.left 12
                        , cpu = False
                        , peer = Just p.peer
                        }
                    )

        withHost =
            case cfg.me of
                Nothing ->
                    fromPeers

                Just meId ->
                    if List.any (\s -> s.peer == Just meId) fromPeers then
                        fromPeers

                    else
                        { name = String.left 12 cfg.myName, cpu = False, peer = Just meId }
                            :: fromPeers

        used =
            List.map .name withHost

        fillers =
            fillCpu cfg.cpuCount used cfg.cpuNames
                |> List.map (\n -> { name = n, cpu = True, peer = Nothing })
    in
    uniqNames (List.take 10 (withHost ++ fillers))


fillCpu : Int -> List String -> List String -> List String
fillCpu n used names =
    let
        go left available acc =
            if left <= 0 then
                List.reverse acc

            else
                case List.filter (\x -> not (List.member x (used ++ acc))) available of
                    [] ->
                        List.reverse (("CPU" :: acc) |> List.take n)

                    next :: _ ->
                        go (left - 1) available (next :: acc)
    in
    go n names []


uniqNames : List SeatPlan -> List SeatPlan
uniqNames plans =
    let
        step plan ( seen, acc ) =
            let
                base =
                    if String.trim plan.name == "" then
                        "Giocatore"

                    else
                        String.left 12 (String.trim plan.name)

                name =
                    uniqueName base seen 1
            in
            ( name :: seen, { plan | name = name } :: acc )
    in
    List.foldl step ( [], [] ) plans
        |> Tuple.second
        |> List.reverse


uniqueName : String -> List String -> Int -> String
uniqueName base seen k =
    let
        candidate =
            if k == 1 then
                base

            else
                String.left 10 base ++ " " ++ String.fromInt k
    in
    if List.member candidate seen then
        uniqueName base seen (k + 1)

    else
        candidate


rematchPlans : List String -> List Binding -> List Match.Seat -> List String -> List SeatPlan
rematchPlans _ bindings seats presentPeers =
    let
        here =
            presentPeers
    in
    List.map2
        (\b seat ->
            let
                wasCpu =
                    seat.cpu

                stillHere =
                    case b.peer of
                        Just pid ->
                            List.member pid here

                        Nothing ->
                            False

                cpu =
                    wasCpu || not stillHere
            in
            { name = seat.name
            , cpu = cpu
            , peer =
                if wasCpu then
                    Nothing

                else
                    b.peer
            }
        )
        bindings
        seats



-- SNAPSHOT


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

        pr =
            Match.prompt m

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
                    || pr
                    /= Nothing
                    || Match.phase m
                    /= Match.Play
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
            , pr = Maybe.map (promptView m) pr
            , cd = countdownView inp
            , go = inp.go
            , fx = inp.fx
            }
    in
    ( snap, seq1 )


encodeEmitSt : Snapshot -> Encode.Value
encodeEmitSt snap =
    Encode.object
        [ ( "op", Encode.string "emit" )
        , ( "topic", Encode.string "st" )
        , ( "data", Protocol.encodeSnapshot (Protocol.trimSnapshot snap) )
        ]


{-| Host leave: emit closed `st` before `leave` (policy lives in Elm).
-}
encodeClosedSt : Encode.Value
encodeClosedSt =
    Encode.object
        [ ( "op", Encode.string "emit" )
        , ( "topic", Encode.string "st" )
        , ( "data", Encode.object [ ( "closed", Encode.int 1 ) ] )
        ]


fxFromLocal : List Fx.Fx -> List FxEvent
fxFromLocal =
    List.filterMap
        (\fx ->
            case fx of
                Fx.Sfx k ->
                    Just (Sfx k)

                Fx.Buzz (Fx.BuzzMs ms) ->
                    Just (Buzz ms)

                Fx.Buzz (Fx.BuzzPattern _) ->
                    Just (Buzz 40)

                Fx.Toast t ->
                    Just (Toast t.big t.sub)

                Fx.Shout w ->
                    Just (Shout w)

                Fx.Take t ->
                    Just (Take t.owner t.n t.big)
        )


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
    case Match.phase m of
        Match.Play ->
            Match.nextSeat m

        Match.Jack ->
            -- jack queue head not exposed; fall back to next
            Match.nextSeat m

        Match.Timer ->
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
