module Fx exposing
    ( Buzz(..)
    , Fx(..)
    , TakeInfo
    , ToastInfo
    , diff
    , slapCardId
    )

{-| Pure FX events from Match before→after diffs.
FX never calls Match.apply / autoStep.
-}

import Copy
import Domain.Match as Match exposing (Match)
import Domain.Match.Types exposing (Mode(..), Prompt(..))



-- Types


type Buzz
    = BuzzMs Int
    | BuzzPattern (List Int)


type alias TakeInfo =
    { owner : Int
    , n : Int
    , big : Int
    }


type alias ToastInfo =
    { big : String
    , sub : String
    }


type Fx
    = Sfx String
    | Buzz Buzz
    | Toast ToastInfo
    | Shout String
    | Take TakeInfo



-- Diff (Match before → after)


diff : Match -> Match -> List Fx
diff prev next =
    List.concat
        [ trisEvents prev next
        , takeEvents prev next
        , slapEvents prev next
        , pendEvents prev next
        , claimEvents prev next
        , blockEvents prev next
        , phaseEvents prev next
        , promptEvents prev next
        , outEvents prev next
        , winEvents prev next
        , timerExpireEvents prev next
        ]


{-| New center top card id when a card was slapped onto the pile (not tris/take clear).
-}
slapCardId : Maybe Match -> Match -> Maybe Int
slapCardId maybePrev next =
    case maybePrev of
        Nothing ->
            Nothing

        Just prev ->
            let
                pc =
                    Match.center prev

                nc =
                    Match.center next
            in
            if List.length nc > List.length pc then
                List.reverse nc |> List.head |> Maybe.map .id

            else
                Nothing



-- Event detectors


trisEvents : Match -> Match -> List Fx
trisEvents prev next =
    if Match.trisCount next > Match.trisCount prev then
        let
            burnedN =
                Match.burned next - Match.burned prev

            rank =
                Match.center prev
                    |> List.reverse
                    |> List.head
                    |> Maybe.map .rank
                    |> Maybe.withDefault "?"
        in
        [ Sfx "tris"
        , Buzz (BuzzMs 80)
        , Toast
            { big = "Tris di " ++ rank ++ "!"
            , sub = String.fromInt burnedN ++ " carte bruciate"
            }
        ]

    else
        []


takeEvents : Match -> Match -> List Fx
takeEvents prev next =
    case ( Match.pendOwner prev, Match.pendOwner next ) of
        ( Just o, Nothing ) ->
            let
                pile =
                    Match.center prev

                n =
                    List.length pile
            in
            if n > 0 && List.isEmpty (Match.center next) && Match.trisCount next == Match.trisCount prev then
                let
                    big =
                        bigLevel (takeScore pile)

                    wasEmpty =
                        seatDeckLen prev o == 0

                    takeSfx =
                        Sfx "take"
                            :: (if big > 0 then
                                    [ Sfx "jack" ]

                                else
                                    []
                               )

                    dead =
                        if wasEmpty then
                            shoutFx "dead"

                        else
                            []
                in
                takeSfx ++ dead ++ [ Take { owner = o, n = n, big = big } ]

            else
                []

        _ ->
            []


{-| Shout visual + gated SFX key (`sh_<word>`) so Elm `gateSound` owns audio.
-}
shoutFx : String -> List Fx
shoutFx w =
    [ Sfx ("sh_" ++ w), Shout w ]


slapEvents : Match -> Match -> List Fx
slapEvents prev next =
    let
        pc =
            Match.center prev

        nc =
            Match.center next

        grew =
            List.length nc > List.length pc

        tris =
            Match.trisCount next > Match.trisCount prev
    in
    if grew && not tris then
        let
            top =
                List.reverse nc |> List.head

            firstSpecial =
                List.length nc
                    == 1
                    && (case top of
                            Just c ->
                                isSpecialFirst c

                            Nothing ->
                                False
                       )

            culo =
                if firstSpecial then
                    shoutFx "culo"

                else
                    []
        in
        Sfx "slap" :: culo

    else
        []


pendEvents : Match -> Match -> List Fx
pendEvents prev next =
    case ( Match.pendOwner prev, Match.pendOwner next ) of
        ( Nothing, Just o ) ->
            case Match.claim prev of
                Just cl ->
                    [ Toast
                        { big = claimLabel cl.kind ++ " a segno!"
                        , sub = "Nessuno risponde: prende " ++ Copy.seatName next o
                        }
                    ]

                Nothing ->
                    let
                        nm =
                            Copy.seatName next o

                        sp =
                            Match.pendSpecial next
                    in
                    [ Sfx "power"
                    , Buzz (BuzzMs 60)
                    , Toast
                        { big =
                            if sp then
                                "Jolly speciale!"

                            else
                                "Jolly!"
                        , sub =
                            nm
                                ++ " si prende tutto"
                                ++ (if sp then
                                        " e ognuno mischia il suo mazzo"

                                    else
                                        ""
                                   )
                        }
                    ]

        _ ->
            []


claimEvents : Match -> Match -> List Fx
claimEvents prev next =
    case ( Match.claim prev, Match.claim next ) of
        ( Nothing, Just cl ) ->
            let
                papi =
                    if cl.kind == "K" then
                        shoutFx "papi"

                    else
                        []
            in
            Sfx "power" :: Buzz (BuzzMs 25) :: papi

        _ ->
            []


blockEvents : Match -> Match -> List Fx
blockEvents prev next =
    case ( Match.claim prev, Match.claim next, Match.pendOwner next ) of
        ( Just cl, Nothing, Nothing ) ->
            if Match.isJacking next || Match.isPrompting next then
                []

            else
                let
                    top =
                        Match.center next |> List.reverse |> List.head

                    mama =
                        cl.kind
                            == "K"
                            && (case top of
                                    Just c ->
                                        c.rank == "Q"

                                    Nothing ->
                                        False
                               )
                in
                if mama then
                    Sfx "block" :: shoutFx "mama"

                else if Maybe.map .last (Match.claim prev) == Just True then
                    [ Sfx "block"
                    , Toast
                        { big = "Serie interrotta"
                        , sub = "Tempo scaduto: nessuno prende niente"
                        }
                    ]

                else
                    [ Sfx "block" ]

        _ ->
            []


phaseEvents : Match -> Match -> List Fx
phaseEvents prev next =
    let
        fromPlayish =
            Match.isPlaying prev || Match.isPrompting prev
    in
    if fromPlayish && Match.isJacking next then
        [ Sfx "power"
        , Buzz (BuzzMs 50)
        , Toast
            { big = "Jack Rosso!"
            , sub = "Tutti scartano una carta: chi cala una Q si salva"
            }
        ]

    else if fromPlayish && Match.isTiming next then
        let
            x =
                Match.discardX next
        in
        [ Toast
            { big = "Tempo!"
            , sub =
                "Tutti scartano "
                    ++ String.fromInt x
                    ++ (if x == 1 then
                            " carta"

                        else
                            " carte"
                       )
            }
        ]

    else
        []


promptEvents : Match -> Match -> List Fx
promptEvents prev next =
    case ( Match.mode prev, Match.mode next ) of
        ( _, Prompting (Regolamento r) ) ->
            if Match.isPrompting prev then
                []

            else
                [ Sfx "power"
                , Buzz (BuzzMs 50)
                , Toast
                    { big = "Carta Regolamento!"
                    , sub =
                        Copy.seatName next r.seat
                            ++ " pesca "
                            ++ (if r.kk == 2 then
                                    "due carte"

                                else
                                    "una carta"
                               )
                            ++ " da ogni mazzo"
                    }
                ]

        _ ->
            -- swap toast when decks exchanged is presentation-best-effort via Main log paths
            []


outEvents : Match -> Match -> List Fx
outEvents prev next =
    let
        prevSeats =
            Match.seats prev

        nextSeats =
            Match.seats next
    in
    List.map2 Tuple.pair prevSeats nextSeats
        |> List.filterMap
            (\( a, b ) ->
                if a.alive && not b.alive then
                    Just
                        [ Sfx "out"
                        , Buzz (BuzzMs 120)
                        , Toast { big = b.name ++ " è fuori!", sub = "" }
                        ]

                else
                    Nothing
            )
        |> List.concat


winEvents : Match -> Match -> List Fx
winEvents prev next =
    if not (Match.isOver prev) && Match.isOver next then
        [ Sfx "win" ]

    else
        []


timerExpireEvents : Match -> Match -> List Fx
timerExpireEvents prev next =
    if not (Match.timerExpired prev) && Match.timerExpired next then
        [ Sfx "alarm"
        , Buzz (BuzzPattern [ 100, 60, 100 ])
        , Toast
            { big = "Tempo scaduto!"
            , sub =
                if Match.claim next /= Nothing then
                    "Si chiude la serie, poi si scarta"

                else
                    ""
            }
        ]

    else
        []



-- Helpers


seatDeckLen : Match -> Int -> Int
seatDeckLen m i =
    Match.seats m
        |> List.drop i
        |> List.head
        |> Maybe.map (\s -> List.length s.deck)
        |> Maybe.withDefault 0


isSpecialFirst : Match.Card -> Bool
isSpecialFirst c =
    c.rank
        == "JK"
        || c.rank
        == "RG"
        || (c.rank == "J" && (c.suit == "♥" || c.suit == "♦"))


claimLabel : String -> String
claimLabel kind =
    case kind of
        "A" ->
            "Asso"

        "2" ->
            "Due"

        "3" ->
            "Tre"

        "K" ->
            "K"

        _ ->
            kind


takeScore : List Match.Card -> Int
takeScore cards =
    List.length cards
        + List.sum (List.map cardBonus cards)


cardBonus : Match.Card -> Int
cardBonus c =
    if c.rank == "JK" || c.rank == "RG" then
        4

    else if c.rank == "J" && (c.suit == "♥" || c.suit == "♦") then
        3

    else if c.rank == "A" || c.rank == "2" || c.rank == "3" || c.rank == "K" then
        2

    else
        0


bigLevel : Int -> Int
bigLevel score =
    if score >= 34 then
        2

    else if score >= 20 then
        1

    else
        0
