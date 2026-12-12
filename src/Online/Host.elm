module Online.Host exposing
    ( Binding
    , HostIntent(..)
    , HostState
    , LeaveOut
    , SeatPlan
    , bindingsFromPlans
    , decodeActMsg
    , decodePeersDelta
    , encodeClosedSt
    , encodeEmitSt
    , fxFromLocal
    , init
    , interpretAct
    , lobbySeatPlans
    , rematchPlans
    , seatBack
    , seatForPeer
    , seatLeft
    , uniqNames
    )

{-| Host-authoritative online Table helpers.
Seam 3: peer id + away live outside Domain.Match.Seat.
Match→Snapshot projection lives in Online.Snapshot.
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



-- WIRE EMIT / FX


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
