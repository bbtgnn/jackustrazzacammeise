module Local.Fx exposing
    ( Buzz(..)
    , Fx(..)
    , Overlay
    , Pct
    , SparkSpec
    , TakeInfo
    , TkMs
    , ToastInfo
    , decoder
    , diff
    , emptyOverlay
    , encode
    , gateSound
    , jackpotParticlesEnabled
    , jackpotSparkSpec
    , mediaCmds
    , overlayFrom
    , pilePct
    , reducedMotionSkips
    , scheduleHold
    , seatPct
    , shoutSparkSpec
    , slapCardId
    , sparksEnabled
    , takeFlyEnabled
    , tkMs
    )

{-| Pure FX: Match before→after diffs, media codec, sound gate, overlay policy.
FX never calls Match.apply / autoStep.
-}

import Domain.Match as Match exposing (Match)
import Json.Decode as Decode exposing (Decoder)
import Json.Encode as Encode
import Local.Settings exposing (Speed(..))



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


type alias Overlay =
    { toast : Maybe ToastInfo
    , shout : Maybe String
    , take : Maybe TakeInfo
    , jackpot : Maybe Int
    }


type alias Pct =
    { x : Float
    , y : Float
    }


type alias TkMs =
    { show : Int
    , fly : Int
    }


{-| Particle burst colors + count (oracle/JS parity).
-}
type alias SparkSpec =
    { colors : List String
    , n : Int
    }


emptyOverlay : Overlay
emptyOverlay =
    { toast = Nothing, shout = Nothing, take = Nothing, jackpot = Nothing }



-- Timings / policy


tkMs : Speed -> TkMs
tkMs speed =
    case speed of
        Slow ->
            { show = 1800, fly = 1900 }

        Norm ->
            { show = 1150, fly = 1300 }

        Fast ->
            { show = 600, fly = 700 }


{-| Reduced-motion skips heavy WAAPI juice; toast/shout/sfx may still show/play.
-}
reducedMotionSkips : String -> Bool
reducedMotionSkips kind =
    kind == "fly" || kind == "jackpot" || kind == "sparks"


{-| Whether take fly clones/translate path should render.
`prefersReduced` comes from `prefers-reduced-motion: reduce`.
When skipped, `+n` float and seat `got` pulse still show.
-}
takeFlyEnabled : Bool -> Bool
takeFlyEnabled prefersReduced =
    not (prefersReduced && reducedMotionSkips "fly")


{-| Jackpot particle burst; banner text still shows under reduced-motion.
-}
jackpotParticlesEnabled : Bool -> Bool
jackpotParticlesEnabled prefersReduced =
    not (prefersReduced && reducedMotionSkips "jackpot")


{-| Shout spark burst; shout text still shows under reduced-motion.
-}
sparksEnabled : Bool -> Bool
sparksEnabled prefersReduced =
    not (prefersReduced && reducedMotionSkips "sparks")


jackpotSparkSpec : Int -> SparkSpec
jackpotSparkSpec lv =
    { colors =
        [ "#ffe066"
        , "#ff5c8a"
        , "#4fc3ff"
        , "#7ee081"
        , "#ffffff"
        , "#ff8a3d"
        , "#c77dff"
        , "#f4b63c"
        ]
    , n =
        if lv > 1 then
            70

        else
            36
    }


shoutSparkSpec : String -> Maybe SparkSpec
shoutSparkSpec w =
    case w of
        "papi" ->
            Just { colors = [ "#ffe066", "#ffd23f", "#fff6c8" ], n = 24 }

        "mama" ->
            Just { colors = [ "#ff6fae", "#ffb3d6", "#ffffff" ], n = 24 }

        "dead" ->
            Just { colors = [ "#b8ff9a", "#6fdc5c", "#e8ffe0" ], n = 24 }

        "culo" ->
            Just { colors = [ "#8dff7a", "#ffe066", "#ffffff" ], n = 14 }

        _ ->
            Nothing


{-| Seat chip % inside `#felt` — same formula as `seatChip` / `guestSeatChip`.
-}
seatPct : Int -> Int -> Int -> Pct
seatPct n me i =
    let
        angle =
            pi / 2 + toFloat (modBy n (i - me)) * 2 * pi / toFloat n
    in
    { x = 50 + 40 * cos angle
    , y = 50 + 40 * sin angle
    }


{-| Pile / mid marker % inside `#felt`.
-}
pilePct : Pct
pilePct =
    { x = 50, y = 50 }


scheduleHold : Speed -> List Fx -> Int
scheduleHold speed events =
    List.foldl
        (\fx acc ->
            max acc
                (case fx of
                    Take t ->
                        let
                            base =
                                (tkMs speed).fly + 400
                        in
                        if t.big > 0 then
                            base + 900

                        else
                            base

                    Toast _ ->
                        (tkMs speed).show

                    Shout _ ->
                        750

                    _ ->
                        0
                )
        )
        0
        events


overlayFrom : List Fx -> Overlay
overlayFrom events =
    List.foldl
        (\fx acc ->
            case fx of
                Toast t ->
                    { acc | toast = Just t }

                Shout w ->
                    { acc | shout = Just w }

                Take t ->
                    { acc
                        | take = Just t
                        , jackpot =
                            if t.big > 0 then
                                Just t.big

                            else
                                acc.jackpot
                    }

                _ ->
                    acc
        )
        emptyOverlay
        events



-- Sound gate / media


gateSound : Bool -> List Fx -> List Fx
gateSound sound events =
    if sound then
        events

    else
        List.filter
            (\fx ->
                case fx of
                    Sfx _ ->
                        False

                    Buzz _ ->
                        False

                    _ ->
                        True
            )
            events


{-| Port-bound media: unlock/sfx/buzz only. Toast/shout/take/jackpot visuals stay in Elm.
-}
mediaCmds : List Fx -> List Encode.Value
mediaCmds events =
    List.filterMap
        (\fx ->
            case fx of
                Sfx _ ->
                    Just (encode fx)

                Buzz _ ->
                    Just (encode fx)

                Toast _ ->
                    Nothing

                Shout _ ->
                    Nothing

                Take _ ->
                    Nothing
        )
        events



-- Codec


encode : Fx -> Encode.Value
encode fx =
    case fx of
        Sfx k ->
            Encode.object
                [ ( "t", Encode.string "sfx" )
                , ( "k", Encode.string k )
                ]

        Buzz (BuzzMs ms) ->
            Encode.object
                [ ( "t", Encode.string "buzz" )
                , ( "ms", Encode.int ms )
                ]

        Buzz (BuzzPattern ms) ->
            Encode.object
                [ ( "t", Encode.string "buzz" )
                , ( "ms", Encode.list Encode.int ms )
                ]

        Toast t ->
            Encode.object
                [ ( "t", Encode.string "toast" )
                , ( "b", Encode.string t.big )
                , ( "s", Encode.string t.sub )
                ]

        Shout w ->
            Encode.object
                [ ( "t", Encode.string "shout" )
                , ( "w", Encode.string w )
                ]

        Take t ->
            Encode.object
                [ ( "t", Encode.string "take" )
                , ( "o", Encode.int t.owner )
                , ( "n", Encode.int t.n )
                , ( "big", Encode.int t.big )
                ]


decoder : Decoder Fx
decoder =
    Decode.field "t" Decode.string
        |> Decode.andThen
            (\t ->
                case t of
                    "sfx" ->
                        Decode.map Sfx (Decode.field "k" Decode.string)

                    "buzz" ->
                        Decode.field "ms" buzzDecoder

                    "toast" ->
                        Decode.map2 (\b s -> Toast { big = b, sub = s })
                            (Decode.field "b" Decode.string)
                            (Decode.oneOf [ Decode.field "s" Decode.string, Decode.succeed "" ])

                    "shout" ->
                        Decode.map Shout (Decode.field "w" Decode.string)

                    "take" ->
                        Decode.map3
                            (\o n big -> Take { owner = o, n = n, big = big })
                            (Decode.field "o" Decode.int)
                            (Decode.field "n" Decode.int)
                            (Decode.oneOf [ Decode.field "big" Decode.int, Decode.succeed 0 ])

                    _ ->
                        Decode.fail ("unknown media t: " ++ t)
            )


buzzDecoder : Decoder Fx
buzzDecoder =
    Decode.oneOf
        [ Decode.map (Buzz << BuzzMs) Decode.int
        , Decode.map (Buzz << BuzzPattern) (Decode.list Decode.int)
        ]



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
                        , sub = "Nessuno risponde: prende " ++ seatName next o
                        }
                    ]

                Nothing ->
                    let
                        nm =
                            seatName next o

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
        ( _, Match.Prompting (Match.Regolamento r) ) ->
            if Match.isPrompting prev then
                []

            else
                [ Sfx "power"
                , Buzz (BuzzMs 50)
                , Toast
                    { big = "Carta Regolamento!"
                    , sub =
                        seatName next r.seat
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


seatName : Match -> Int -> String
seatName m i =
    Match.seats m
        |> List.drop i
        |> List.head
        |> Maybe.map .name
        |> Maybe.withDefault ("#" ++ String.fromInt i)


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
