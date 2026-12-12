module Domain.Deal exposing
    ( StartConfig
    , shuffleDeck
    , startMatch
    )

{-| Deal wiring + Session LCG shuffle (deck order matters for online sync).

RNG lock: keep `1103515245 + 12345`. Do not merge with Domain.Match's lcg.

-}

import Domain.Match as Match exposing (Match)


type alias StartConfig =
    { names : List String
    , cpus : List Bool
    , dealer : Int
    , deck : List Match.Card
    , minSeconds : Maybe Int
    }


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


{-| Deterministic Fisher–Yates using a linear congruential seed.
Session LCG: `1103515245 + 12345` (not Match.lcg).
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
