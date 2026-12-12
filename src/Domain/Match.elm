module Domain.Match exposing
    ( Card
    , Claim
    , DealConfig
    , LayoutConfig
    , LayoutSeat
    , Match
    , RegState
    , Seat
    , SwapState
    , afkMs
    , apply
    , autoResolve
    , autoStep
    , beginWait
    , buildDeck
    , burned
    , center
    , claim
    , cpuRegPick
    , cpuSwap
    , deal
    , discardX
    , fromLayout
    , isJacking
    , isOver
    , isPlaying
    , isPrompting
    , isTiming
    , isWaiting
    , mode
    , nextSeat
    , pendOwner
    , pendSpecial
    , phase
    , prompt
    , promptSeat
    , seatAlive
    , seatIsCpu
    , seats
    , timerExpired
    , timerSet
    , trisCount
    , winner
    )

{-| Pure Match engine facade: deal, play/claim, specials, AFK / CPU helpers.

Custom types (`Action`, `Answer`, `Mode`, `Phase`, `Prompt`, `RegStage`) live in
`Domain.Match.Types` — import that module (often `as Match`) where constructors
are pattern-matched or built. Type aliases and values stay here.

-}

import Domain.Card as DomainCard
import Domain.Match.Cpu as Cpu
import Domain.Match.Internal as Internal
import Domain.Match.Play as MatchPlay
import Domain.Match.Types as Types exposing (Action(..), Answer(..), Mode(..), Phase(..), Prompt(..))
import Domain.Rng as Rng
import StateMachine exposing (untag)


type alias Card =
    DomainCard.Card


type alias Seat =
    Types.Seat


type alias Claim =
    Types.Claim


type alias RegState =
    Types.RegState


type alias SwapState =
    Types.SwapState


type alias Match =
    Internal.Match


{-| Oracle AFK window (ms) for wait / Prompt auto-resolve.
-}
afkMs : Int
afkMs =
    10000


type alias DealConfig =
    { names : List String
    , dealer : Int
    , deck : List Card
    }


type alias LayoutSeat =
    { name : String
    , cards : List Card
    , cpu : Bool
    }


type alias LayoutConfig =
    { seats : List LayoutSeat
    , center : List Card
    , next : Int
    , timerSet : Int
    , discardX : Int
    }


buildDeck : List Card
buildDeck =
    DomainCard.buildDeck


deal : DealConfig -> Match
deal cfg =
    let
        n =
            List.length cfg.names

        per =
            110 // n

        emptySeats : List Seat
        emptySeats =
            List.map
                (\name ->
                    { name = name
                    , cpu = False
                    , deck = []
                    , alive = True
                    , outOrder = 0
                    }
                )
                cfg.names

        start =
            modBy n (cfg.dealer + 1)

        dealtSeats : List Seat
        dealtSeats =
            List.foldl
                (\card ( i, seats_ ) ->
                    ( modBy n (i + 1), pushCard i card seats_ )
                )
                ( start, emptySeats )
                (List.take (per * n) cfg.deck)
                |> Tuple.second

        centerCards =
            List.drop (per * n) cfg.deck

        band =
            Internal.row n
    in
    Internal.blankMatch dealtSeats centerCards start (band.t * 60) band.x


fromLayout : LayoutConfig -> Match
fromLayout cfg =
    Internal.blankMatch
        (List.map
            (\s ->
                { name = s.name
                , cpu = s.cpu
                , deck = s.cards
                , alive = True
                , outOrder = 0
                }
            )
            cfg.seats
        )
        cfg.center
        cfg.next
        cfg.timerSet
        cfg.discardX


pushCard : Int -> Card -> List Seat -> List Seat
pushCard i card seats_ =
    List.indexedMap
        (\j s ->
            if j == i then
                { s | deck = s.deck ++ [ card ] }

            else
                s
        )
        seats_



-- Getters


seats : Match -> List Seat
seats m =
    m.seats


center : Match -> List Card
center m =
    m.center


claim : Match -> Maybe Claim
claim m =
    m.claim


mode : Match -> Mode
mode m =
    case m.mode of
        Internal.Free _ ->
            Playing

        Internal.AtPrompt s ->
            Prompting (untag s)

        Internal.AtJack _ ->
            Jacking

        Internal.AtTimer _ ->
            Timing


prompt : Match -> Maybe Prompt
prompt m =
    case mode m of
        Prompting p ->
            Just p

        _ ->
            Nothing


promptSeat : Match -> Maybe Int
promptSeat m =
    case mode m of
        Prompting (Regolamento r) ->
            Just r.seat

        Prompting (Swap sp) ->
            Just sp.seat

        _ ->
            Nothing


seatIsCpu : Match -> Int -> Bool
seatIsCpu m i =
    seats m
        |> List.drop i
        |> List.head
        |> Maybe.map .cpu
        |> Maybe.withDefault True


phase : Match -> Phase
phase m =
    case mode m of
        Playing ->
            Play

        Prompting _ ->
            Play

        Jacking ->
            Jack

        Timing ->
            Timer


isPlaying : Match -> Bool
isPlaying m =
    mode m == Playing


isPrompting : Match -> Bool
isPrompting m =
    case mode m of
        Prompting _ ->
            True

        _ ->
            False


isJacking : Match -> Bool
isJacking m =
    mode m == Jacking


isTiming : Match -> Bool
isTiming m =
    mode m == Timing


isOver : Match -> Bool
isOver m =
    m.over


nextSeat : Match -> Int
nextSeat m =
    m.next


timerSet : Match -> Int
timerSet m =
    m.timerSet


discardX : Match -> Int
discardX m =
    m.discardX


timerExpired : Match -> Bool
timerExpired m =
    m.timerExpired


pendOwner : Match -> Maybe Int
pendOwner m =
    Maybe.map .owner m.pend


pendSpecial : Match -> Bool
pendSpecial m =
    Maybe.map .special m.pend |> Maybe.withDefault False


seatAlive : Match -> Int -> Bool
seatAlive m i =
    Internal.seatAt i m.seats |> Maybe.map .alive |> Maybe.withDefault False


winner : Match -> Maybe Int
winner m =
    m.winnerIndex


burned : Match -> Int
burned m =
    m.burned


trisCount : Match -> Int
trisCount m =
    m.tris


isWaiting : Match -> Bool
isWaiting m =
    m.waiting


beginWait : Match -> Match
beginWait m =
    if m.over then
        m

    else
        { m | waiting = True }



-- Transition (apply↔autoStep loop stays here)


apply : Action -> Match -> Match
apply action m =
    if m.over then
        m

    else
        case action of
            Step ->
                MatchPlay.step { m | waiting = False } |> Internal.checkOut

            ExpireTimer ->
                expireTimer m

            Answer ans ->
                MatchPlay.answer ans m |> Internal.checkOut

            ExpireAfk ->
                expireAfk m


expireTimer : Match -> Match
expireTimer m =
    let
        m1 =
            { m | timerExpired = True }
    in
    case m1.claim of
        Just cl ->
            { m1 | claim = Just { cl | last = True } }

        Nothing ->
            m1


{-| After 10s AFK: one autoStep on Prompt, or Step while waiting (humanTap).
-}
expireAfk : Match -> Match
expireAfk m =
    case prompt m of
        Just _ ->
            autoStep m

        Nothing ->
            if m.waiting then
                apply Step { m | waiting = False }

            else
                m


cpuRegPick : List Card -> Int
cpuRegPick =
    Cpu.cpuRegPick


cpuSwap : Int -> List Int -> Match -> Match
cpuSwap =
    Cpu.cpuSwap


{-| One automatic Prompt answer (oracle autoStep). Omits dead `order` stage.
-}
autoStep : Match -> Match
autoStep m =
    case prompt m of
        Just (Swap sp) ->
            m
                |> Cpu.cpuSwap sp.seat sp.eligible
                |> (\m1 -> apply (Answer Done) m1)

        Just (Regolamento r) ->
            case r.stage of
                Types.Pick ->
                    let
                        t =
                            List.drop r.ti r.targets |> List.head |> Maybe.withDefault -1

                        deckLen =
                            Internal.seatAt t m.seats
                                |> Maybe.map (\s -> List.length s.deck)
                                |> Maybe.withDefault 0
                    in
                    if deckLen <= 0 then
                        m

                    else
                        let
                            ( idx, rng1 ) =
                                Rng.randIndex deckLen m.rng
                        in
                        apply (Answer (PickFromTarget idx)) { m | rng = rng1 }

                Types.RegPlay ->
                    let
                        cards =
                            List.map .card r.drawn

                        idx =
                            Cpu.cpuRegPick cards
                    in
                    apply (Answer (PlayDrawn idx)) m

        Nothing ->
            m


{-| Resolve Prompt fully (oracle autoResolve, max 300 steps).
-}
autoResolve : Match -> Match
autoResolve m =
    autoResolveN 300 m


autoResolveN : Int -> Match -> Match
autoResolveN n m =
    if n <= 0 || prompt m == Nothing || m.over then
        m

    else
        autoResolveN (n - 1) (autoStep m)
