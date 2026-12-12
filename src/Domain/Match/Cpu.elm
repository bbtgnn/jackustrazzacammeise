module Domain.Match.Cpu exposing
    ( cpuRegPick
    , cpuSwap
    )

{-| CPU helpers for Regolamento pick scoring and Swap.
-}

import Domain.Card exposing (Card, isRedJ)
import Domain.Match.Internal as Internal exposing (Match)


{-| Oracle: PRI JK:10 RG:9 A:7 2:6 3:5 K:4.5; red J → 4 always (no special); else +0.5 if special.
-}
cpuRegPick : List Card -> Int
cpuRegPick drawn =
    let
        score c =
            -- oracle: isRedJ(d.c)?4:(PRI[d.c.r]||0)+(d.c.sp?.5:0)
            if isRedJ c then
                4

            else
                let
                    base =
                        case c.rank of
                            "JK" ->
                                10

                            "RG" ->
                                9

                            "A" ->
                                7

                            "2" ->
                                6

                            "3" ->
                                5

                            "K" ->
                                4.5

                            _ ->
                                0

                    bonus =
                        if c.special then
                            0.5

                        else
                            0
                in
                base + bonus

        fold ( idx, c ) ( bestIdx, bestScore ) =
            let
                s =
                    score c
            in
            if s > bestScore then
                ( idx, s )

            else
                ( bestIdx, bestScore )
    in
    List.indexedMap Tuple.pair drawn
        |> List.foldl fold ( 0, -1 )
        |> Tuple.first


{-| Oracle cpuSwap: baffi-owner path vs director path (diff > 4).
-}
cpuSwap : Int -> List Int -> Match -> Match
cpuSwap owner eligible m =
    let
        sz j =
            Internal.seatAt j m.seats |> Maybe.map (\s -> List.length s.deck) |> Maybe.withDefault 0

        bySizeDesc a b =
            compare (sz b) (sz a)
    in
    if List.member owner eligible then
        let
            others =
                List.filter (\j -> j /= owner) eligible
                    |> List.sortWith bySizeDesc
        in
        case List.head others of
            Just b ->
                if sz b > sz owner then
                    Internal.swapDecks owner b m

                else
                    m

            Nothing ->
                m

    else
        let
            sorted =
                List.sortWith bySizeDesc eligible
        in
        case ( List.head sorted, List.head (List.reverse sorted) ) of
            ( Just big, Just small ) ->
                if sz big - sz small > 4 then
                    Internal.swapDecks big small m

                else
                    m

            _ ->
                m
