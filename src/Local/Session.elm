module Local.Session exposing
    ( StartConfig
    , afkFraction
    , afkPromptLog
    , afkWaitLog
    , canSchedule
    , claimBanner
    , delayMs
    , formatTimer
    , needsHumanTap
    , promptSeat
    , seatName
    , shuffleDeck
    , startMatch
    )

{-| Pure local Match session helpers: deal wiring, speed delays, tap gates.
-}

import Domain.Match as Match exposing (Match, Phase(..))
import Local.Settings exposing (Speed(..))


type alias StartConfig =
    { names : List String
    , cpus : List Bool
    , dealer : Int
    , deck : List Match.Card
    , minSeconds : Maybe Int
    }


{-| Oracle CPU pace bases (ms) on play phase; non-play uses ~45%.
-}
delayMs : Speed -> Phase -> Int
delayMs speed phase =
    let
        base =
            case speed of
                Slow ->
                    950

                Norm ->
                    560

                Fast ->
                    240
    in
    case phase of
        Play ->
            base

        _ ->
            floor (toFloat base * 0.45)


{-| Oracle `needsTap`: human (non-auto) on Play without pend / bare timer-expire.
-}
needsHumanTap : Bool -> Match -> Bool
needsHumanTap autoplay m =
    if Match.isOver m then
        False

    else if Match.prompt m /= Nothing then
        False

    else if Match.pendOwner m /= Nothing then
        False

    else if Match.phase m /= Play then
        False

    else if Match.timerExpired m && Match.claim m == Nothing then
        False

    else
        let
            i =
                Match.nextSeat m

            seat =
                Match.seats m |> List.drop i |> List.head
        in
        case seat of
            Just s ->
                not s.cpu && not autoplay && s.alive

            Nothing ->
                False


canSchedule : Bool -> Bool -> Bool
canSchedule paused over =
    not paused && not over


startMatch : StartConfig -> Match
startMatch cfg =
    let
        dealt =
            Match.deal
                { names = cfg.names
                , dealer = cfg.dealer
                , deck = cfg.deck
                }

        withCpu =
            { dealt
                | seats =
                    List.map2
                        (\seat cpu -> { seat | cpu = cpu })
                        dealt.seats
                        (cfg.cpus ++ List.repeat (List.length dealt.seats) False)
            }
    in
    case cfg.minSeconds of
        Just mins ->
            { withCpu | timerSet = mins * 60 }

        Nothing ->
            withCpu


formatTimer : Int -> String
formatTimer totalSec =
    let
        s =
            max 0 totalSec

        m =
            s // 60

        r =
            modBy 60 s
    in
    String.fromInt m
        ++ ":"
        ++ (if r < 10 then
                "0" ++ String.fromInt r

            else
                String.fromInt r
           )


seatName : Match -> Int -> String
seatName m i =
    Match.seats m
        |> List.drop i
        |> List.head
        |> Maybe.map .name
        |> Maybe.withDefault ("#" ++ String.fromInt i)


{-| Oracle wait AFK log: `"Name: 10 secondi finiti, scarto automatico."`
-}
afkWaitLog : String -> String
afkWaitLog name =
    name ++ ": 10 secondi finiti, scarto automatico."


{-| Oracle prompt AFK log: `"Name: 10 secondi finiti, scelta automatica."`
-}
afkPromptLog : String -> String
afkPromptLog name =
    name ++ ": 10 secondi finiti, scelta automatica."


{-| Remaining AFK fraction for countdown bars (`leftMs / totalMs`, clamped).
-}
afkFraction : Float -> Float -> Float
afkFraction leftMs totalMs =
    if totalMs <= 0 then
        0

    else
        clamp 0 1 (leftMs / totalMs)


promptSeat : Match -> Maybe Int
promptSeat m =
    case Match.prompt m of
        Just (Match.Regolamento r) ->
            Just r.seat

        Just (Match.Swap sp) ->
            Just sp.seat

        Nothing ->
            Nothing


claimBanner : Match -> String
claimBanner m =
    case Match.prompt m of
        Just _ ->
            case promptSeat m of
                Just i ->
                    seatName m i ++ " sta scegliendo…"

                Nothing ->
                    "Scelta in corso…"

        Nothing ->
            case Match.phase m of
                Match.Timer ->
                    "Scarto del timer: " ++ String.fromInt (Match.discardX m) ++ " carte a testa"

                Match.Jack ->
                    "Jack Rosso: tutti scartano una carta"

                Match.Play ->
                    case Match.pendOwner m of
                        Just o ->
                            seatName m o ++ " prende!"

                        Nothing ->
                            case Match.claim m of
                                Just c ->
                                    claimLine m c

                                Nothing ->
                                    if Match.timerExpired m then
                                        "Tempo scaduto!"

                                    else
                                        ""


claimLine : Match -> Match.Claim -> String
claimLine m c =
    let
        nm =
            seatName m c.owner

        tail =
            if c.last then
                " · ultima chance"

            else
                ""
    in
    case c.kind of
        "K" ->
            case c.left of
                Nothing ->
                    "K di " ++ nm ++ ": la prossima carta decide" ++ tail

                Just 1 ->
                    "K di " ++ nm ++ ": manca 1 carta" ++ tail

                Just n ->
                    "K di " ++ nm ++ ": mancano " ++ String.fromInt n ++ " carte" ++ tail

        "A" ->
            "Asso di " ++ nm ++ leftTail c.left ++ tail

        "2" ->
            "Due di " ++ nm ++ leftTail c.left ++ tail

        "3" ->
            "Tre di " ++ nm ++ leftTail c.left ++ tail

        other ->
            other ++ " di " ++ nm ++ leftTail c.left ++ tail


leftTail : Maybe Int -> String
leftTail left =
    case left of
        Just 1 ->
            ": manca 1"

        Just n ->
            ": mancano " ++ String.fromInt n

        Nothing ->
            ""


{-| Deterministic Fisher–Yates using a linear congruential seed.
-}
shuffleDeck : Int -> List a -> List a
shuffleDeck seed0 xs =
    let
        n =
            List.length xs

        go i seed arr =
            if i <= 0 then
                arr

            else
                let
                    seed1 =
                        modBy 2147483647 (seed * 1103515245 + 12345)

                    j =
                        modBy (i + 1) seed1

                    arr1 =
                        swap i j arr
                in
                go (i - 1) seed1 arr1
    in
    go (n - 1) seed0 xs


swap : Int -> Int -> List a -> List a
swap i j xs =
    let
        a =
            listAt i xs

        b =
            listAt j xs
    in
    case ( a, b ) of
        ( Just va, Just vb ) ->
            List.indexedMap
                (\k v ->
                    if k == i then
                        vb

                    else if k == j then
                        va

                    else
                        v
                )
                xs

        _ ->
            xs


listAt : Int -> List a -> Maybe a
listAt i xs =
    xs |> List.drop i |> List.head
