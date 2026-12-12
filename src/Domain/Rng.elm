module Domain.Rng exposing
    ( fisherYates
    , listTakeAt
    , randIndex
    )

{-| Match-engine RNG (LCG 48271+1). Do not merge with Domain.Deal.shuffleDeck.
-}


lcg : Int -> Int
lcg s =
    modBy 2147483647 (s * 48271 + 1)


randIndex : Int -> Int -> ( Int, Int )
randIndex len seed =
    if len <= 0 then
        ( 0, seed )

    else
        let
            seed1 =
                lcg seed
        in
        ( modBy len seed1, seed1 )


{-| Deterministic Fisher–Yates; LCG seed for testable speciale shuffle.
-}
fisherYates : List a -> Int -> ( List a, Int )
fisherYates list seed0 =
    let
        arr =
            List.reverse list

        n =
            List.length arr

        fy i ( xs, seed ) =
            if i <= 0 then
                ( xs, seed )

            else
                let
                    seed1 =
                        lcg seed

                    j =
                        modBy (i + 1) seed1

                    xs1 =
                        swapIndex i j xs
                in
                fy (i - 1) ( xs1, seed1 )
    in
    if n <= 1 then
        ( list, seed0 )

    else
        let
            ( shuffledRev, seedF ) =
                fy (n - 1) ( arr, seed0 )
        in
        ( List.reverse shuffledRev, seedF )


swapIndex : Int -> Int -> List a -> List a
swapIndex i j xs =
    if i == j then
        xs

    else
        let
            a =
                List.drop i xs |> List.head

            b =
                List.drop j xs |> List.head
        in
        case ( a, b ) of
            ( Just ai, Just bj ) ->
                List.indexedMap
                    (\k x ->
                        if k == i then
                            bj

                        else if k == j then
                            ai

                        else
                            x
                    )
                    xs

            _ ->
                xs


listTakeAt : Int -> List a -> Maybe ( a, List a )
listTakeAt idx xs =
    let
        before =
            List.take idx xs

        after =
            List.drop idx xs
    in
    case after of
        y :: rest ->
            Just ( y, before ++ rest )

        [] ->
            Nothing
