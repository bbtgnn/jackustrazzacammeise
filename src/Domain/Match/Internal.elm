module Domain.Match.Internal exposing
    ( EngineMode(..)
    , JackState
    , Match
    , Pend
    , TimerDiscard
    , TimerState
    , aliveIndices
    , blankMatch
    , burnCenter
    , checkOut
    , checkTris
    , collectTargets
    , fixNext
    , nextAlive
    , nextPayer
    , playingMode
    , row
    , seatAt
    , shuffleAll
    , swapDecks
    , take
    , updateSeat
    )

{-| Hidden Match record + EngineMode + shared helpers.
-}

import Domain.Card exposing (Card, isTrisRank)
import Domain.Match.Types exposing (Claim, Prompt, Seat)
import Domain.Rng as Rng
import StateMachine exposing (Allowed, State(..))


type alias Pend =
    { owner : Int
    , why : String
    , special : Bool
    }


type alias JackState =
    { owner : Int
    , own : Bool
    , queue : List Int
    , exempt : List Int
    }


type alias TimerDiscard =
    { seat : Int
    , left : Int
    }


type alias TimerState =
    { queue : List TimerDiscard
    , first : Int
    }


{-| Internal phantom Mode; payloads stay behind the `mode` / `prompt` seam.
-}
type EngineMode
    = Free (State { jacking : Allowed, timing : Allowed, prompting : Allowed } {})
    | AtPrompt (State { playing : Allowed } Prompt)
    | AtJack (State { playing : Allowed, prompting : Allowed } JackState)
    | AtTimer (State { playing : Allowed } TimerState)


type alias Match =
    { seats : List Seat
    , center : List Card
    , claim : Maybe Claim
    , pend : Maybe Pend
    , mode : EngineMode
    , next : Int
    , timerSet : Int
    , discardX : Int
    , timerExpired : Bool
    , over : Bool
    , outN : Int
    , winnerIndex : Maybe Int
    , burned : Int
    , tris : Int
    , rng : Int
    , waiting : Bool
    }


blankMatch : List Seat -> List Card -> Int -> Int -> Int -> Match
blankMatch seats_ center_ next_ tSet x =
    { seats = seats_
    , center = center_
    , claim = Nothing
    , pend = Nothing
    , mode = playingMode
    , next = next_
    , timerSet = tSet
    , discardX = x
    , timerExpired = False
    , over = False
    , outN = 0
    , winnerIndex = Nothing
    , burned = 0
    , tris = 0
    , rng = 1
    , waiting = False
    }


playingMode : EngineMode
playingMode =
    Free (State {})


{-| Oracle `row(n)` including dx/min for timer tightening.
-}
row : Int -> { t : Int, x : Int, dx : Int, min : Int }
row n =
    if n <= 2 then
        { t = 8, x = 2, dx = 2, min = 90 }

    else if n <= 5 then
        { t = 10, x = 2, dx = 1, min = 120 }

    else if n <= 8 then
        { t = 12, x = 2, dx = 1, min = 120 }

    else
        { t = 15, x = 1, dx = 1, min = 120 }


take : Int -> Match -> Match
take i m =
    let
        n =
            List.length m.center
    in
    if n == 0 then
        m

    else
        updateSeat i
            (\s -> { s | deck = s.deck ++ m.center })
            { m | center = [] }


swapDecks : Int -> Int -> Match -> Match
swapDecks a b m =
    case ( seatAt a m.seats, seatAt b m.seats ) of
        ( Just sa, Just sb ) ->
            m
                |> updateSeat a (\s -> { s | deck = sb.deck })
                |> updateSeat b (\s -> { s | deck = sa.deck })

        _ ->
            m


shuffleAll : Match -> Match
shuffleAll m =
    let
        ( seats1, rng1 ) =
            List.foldl
                (\s ( acc, rng ) ->
                    if s.alive then
                        let
                            ( deck1, rng2 ) =
                                Rng.fisherYates s.deck rng
                        in
                        ( acc ++ [ { s | deck = deck1 } ], rng2 )

                    else
                        ( acc ++ [ s ], rng )
                )
                ( [], m.rng )
                m.seats
    in
    { m | seats = seats1, rng = rng1 }


checkTris : Match -> Bool
checkTris m =
    let
        len =
            List.length m.center
    in
    if len < 3 then
        False

    else
        case List.drop (len - 3) m.center of
            a :: b :: c :: _ ->
                a.rank == b.rank && b.rank == c.rank && isTrisRank a.rank

            _ ->
                False


burnCenter : Match -> Match
burnCenter m =
    let
        len =
            List.length m.center
    in
    { m
        | burned = m.burned + len
        , tris = m.tris + 1
        , center = []
        , claim = Nothing
    }


collectTargets : Int -> Match -> List Int
collectTargets i m =
    let
        go j acc =
            if j == i then
                List.reverse acc

            else
                case seatAt j m.seats of
                    Just s ->
                        if s.alive && not (List.isEmpty s.deck) then
                            go (nextAlive j m) (j :: acc)

                        else
                            go (nextAlive j m) acc

                    Nothing ->
                        List.reverse acc
    in
    go (nextAlive i m) []



-- Elimination


checkOut : Match -> Match
checkOut m =
    if m.over then
        m

    else
        let
            ( seats1, outN1 ) =
                List.foldl
                    (\( i, s ) ( acc, outN ) ->
                        let
                            protected =
                                (case m.claim of
                                    Just cl ->
                                        cl.owner == i

                                    Nothing ->
                                        False
                                )
                                    || (case m.pend of
                                            Just p ->
                                                p.owner == i

                                            Nothing ->
                                                False
                                       )

                            shouldOut =
                                s.alive && List.isEmpty s.deck && not protected
                        in
                        if shouldOut then
                            ( acc ++ [ { s | alive = False, outOrder = outN + 1 } ], outN + 1 )

                        else
                            ( acc ++ [ s ], outN )
                    )
                    ( [], m.outN )
                    (List.indexedMap Tuple.pair m.seats)

            m1 =
                { m | seats = seats1, outN = outN1 }

            aliveIdx =
                aliveIndices m1
        in
        if List.length aliveIdx <= 1 then
            gameOver (List.head aliveIdx) m1

        else
            m1


gameOver : Maybe Int -> Match -> Match
gameOver w m =
    let
        mode1 =
            case m.mode of
                AtPrompt _ ->
                    playingMode

                other ->
                    other
    in
    { m
        | over = True
        , mode = mode1
        , waiting = False
        , winnerIndex = w
    }


aliveIndices : Match -> List Int
aliveIndices m =
    List.indexedMap Tuple.pair m.seats
        |> List.filter (\( _, s ) -> s.alive)
        |> List.map Tuple.first



-- Navigation helpers


seatAt : Int -> List Seat -> Maybe Seat
seatAt i seats_ =
    List.drop i seats_ |> List.head


updateSeat : Int -> (Seat -> Seat) -> Match -> Match
updateSeat i f m =
    { m
        | seats =
            List.indexedMap
                (\j s ->
                    if j == i then
                        f s

                    else
                        s
                )
                m.seats
    }


fixNext : Match -> Int
fixNext m =
    case seatAt m.next m.seats of
        Just s ->
            if s.alive then
                m.next

            else
                case m.claim of
                    Just cl ->
                        nextPayer m.next cl.owner m

                    Nothing ->
                        nextAlive m.next m

        Nothing ->
            m.next


nextAlive : Int -> Match -> Int
nextAlive j m =
    let
        n =
            List.length m.seats

        go k =
            if k > n then
                j

            else
                let
                    idx =
                        modBy n (j + k)
                in
                case seatAt idx m.seats of
                    Just s ->
                        if s.alive && idx /= j then
                            idx

                        else
                            go (k + 1)

                    Nothing ->
                        go (k + 1)
    in
    go 1


nextPayer : Int -> Int -> Match -> Int
nextPayer j owner m =
    let
        n =
            List.length m.seats

        go k =
            if k > n then
                j

            else
                let
                    idx =
                        modBy n (j + k)
                in
                case seatAt idx m.seats of
                    Just s ->
                        if s.alive && idx /= owner then
                            idx

                        else
                            go (k + 1)

                    Nothing ->
                        go (k + 1)
    in
    go 1
