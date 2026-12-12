module Online.Protocol exposing
    ( Action(..)
    , CardArr
    , Countdown
    , FxEvent(..)
    , GoView
    , PromptView(..)
    , SeatView
    , Snapshot
    , decodeAction
    , decodeSnapshot
    , encodeAction
    , encodeSnapshot
    , maxWireBytes
    , trimSnapshot
    )

{-| Oracle `st` Snapshot and `act` wire codec + trim (~3800).
-}

import Json.Decode as Decode exposing (Decoder)
import Json.Encode as Encode



-- CONSTANTS


maxWireBytes : Int
maxWireBytes =
    3800



-- SNAPSHOT


type alias CardArr =
    { id : Int
    , r : String
    , suit : String
    , sp : Bool
    }


type alias SeatView =
    { n : String
    , c : Int
    , cpu : Bool
    , pe : Maybe String
    , au : Bool
    }


type alias Countdown =
    { k : String
    , ms : Float
    , s : Int
    }


type alias GoView =
    { w : String
    , rank : List String
    , st : String
    }


type PromptView
    = PromptReg
        { seat : Int
        , kk : Int
        , stage : String
        , tn : Maybe String
        , tc : Maybe Int
        , left : Maybe Int
        , got : Maybe Int
        , ti : Maybe Int
        , nt : Maybe Int
        , cards : List ( CardArr, String )
        , ord : List Int
        }
    | PromptSwap
        { seat : Int
        , el : List Int
        , ex : List String
        }


type FxEvent
    = Sfx String
    | Buzz Int
    | Take Int Int Int
    | Shout String
    | Toast String String
    | UnknownFx Encode.Value


type alias Snapshot =
    { closed : Bool
    , e : String
    , s : Int
    , tk : String
    , pl : List SeatView
    , top : List CardArr
    , cn : Int
    , bu : Int
    , cl : String
    , hot : Bool
    , bd : List String
    , lg : List String
    , tu : Int
    , w : Int
    , ws : String
    , tl : Float
    , x : Int
    , te : Bool
    , ph : String
    , ov : Bool
    , pa : Bool
    , pz : String
    , pi : Int
    , md : Bool
    , pr : Maybe PromptView
    , cd : Maybe Countdown
    , go : Maybe GoView
    , fx : List FxEvent
    }


emptySnapshot : Snapshot
emptySnapshot =
    { closed = False
    , e = ""
    , s = 0
    , tk = "norm"
    , pl = []
    , top = []
    , cn = 0
    , bu = 0
    , cl = ""
    , hot = False
    , bd = []
    , lg = []
    , tu = -1
    , w = -1
    , ws = ""
    , tl = 0
    , x = 0
    , te = False
    , ph = "play"
    , ov = False
    , pa = False
    , pz = ""
    , pi = -1
    , md = False
    , pr = Nothing
    , cd = Nothing
    , go = Nothing
    , fx = []
    }



-- ACTIONS


type Action
    = Hi
    | Tap Int
    | Pick Int
    | Reg Int
    | Swap Int Int
    | Done
    | Pause
    | Resume
    | Auto Bool
    | Ord Int
    | OrdReset



-- ENCODE


encodeCardArr : CardArr -> Encode.Value
encodeCardArr c =
    Encode.list identity
        [ Encode.int c.id
        , Encode.string c.r
        , Encode.string c.suit
        , Encode.int
            (if c.sp then
                1

             else
                0
            )
        ]


encodeSeat : SeatView -> Encode.Value
encodeSeat p =
    Encode.object
        [ ( "n", Encode.string p.n )
        , ( "c", Encode.int p.c )
        , ( "cpu"
          , Encode.int
                (if p.cpu then
                    1

                 else
                    0
                )
          )
        , ( "pe"
          , case p.pe of
                Just id ->
                    Encode.string id

                Nothing ->
                    Encode.null
          )
        , ( "au"
          , Encode.int
                (if p.au then
                    1

                 else
                    0
                )
          )
        ]


encodePrompt : PromptView -> Encode.Value
encodePrompt pr =
    case pr of
        PromptSwap s ->
            Encode.object
                [ ( "k", Encode.string "swap" )
                , ( "seat", Encode.int s.seat )
                , ( "el", Encode.list Encode.int s.el )
                , ( "ex", Encode.list Encode.string s.ex )
                ]

        PromptReg r ->
            let
                base =
                    [ ( "k", Encode.string "reg" )
                    , ( "seat", Encode.int r.seat )
                    , ( "kk", Encode.int r.kk )
                    , ( "stage", Encode.string r.stage )
                    ]

                pickFields =
                    if r.stage == "pick" then
                        [ ( "tn", Encode.string (Maybe.withDefault "" r.tn) )
                        , ( "tc", Encode.int (Maybe.withDefault 0 r.tc) )
                        , ( "left", Encode.int (Maybe.withDefault 0 r.left) )
                        , ( "got", Encode.int (Maybe.withDefault 0 r.got) )
                        , ( "ti", Encode.int (Maybe.withDefault 0 r.ti) )
                        , ( "nt", Encode.int (Maybe.withDefault 0 r.nt) )
                        ]

                    else
                        [ ( "cards"
                          , Encode.list
                                (\( c, from ) ->
                                    Encode.list identity
                                        [ Encode.int c.id
                                        , Encode.string c.r
                                        , Encode.string c.suit
                                        , Encode.int
                                            (if c.sp then
                                                1

                                             else
                                                0
                                            )
                                        , Encode.string from
                                        ]
                                )
                                r.cards
                          )
                        , ( "ord", Encode.list Encode.int r.ord )
                        ]
            in
            Encode.object (base ++ pickFields)


encodeFx : FxEvent -> Encode.Value
encodeFx fx =
    case fx of
        Sfx k ->
            Encode.object [ ( "t", Encode.string "sfx" ), ( "k", Encode.string k ) ]

        Buzz ms ->
            Encode.object [ ( "t", Encode.string "buzz" ), ( "ms", Encode.int ms ) ]

        Take o n big ->
            Encode.object
                [ ( "t", Encode.string "take" )
                , ( "o", Encode.int o )
                , ( "n", Encode.int n )
                , ( "big", Encode.int big )
                ]

        Shout w ->
            Encode.object [ ( "t", Encode.string "shout" ), ( "w", Encode.string w ) ]

        Toast b s ->
            Encode.object [ ( "t", Encode.string "toast" ), ( "b", Encode.string b ), ( "s", Encode.string s ) ]

        UnknownFx v ->
            v


encodeCountdown : Countdown -> Encode.Value
encodeCountdown c =
    Encode.object
        [ ( "k", Encode.string c.k )
        , ( "ms", Encode.float c.ms )
        , ( "s", Encode.int c.s )
        ]


encodeGo : GoView -> Encode.Value
encodeGo g =
    Encode.object
        [ ( "w", Encode.string g.w )
        , ( "rank", Encode.list Encode.string g.rank )
        , ( "st", Encode.string g.st )
        ]


encodeSnapshot : Snapshot -> Encode.Value
encodeSnapshot snap =
    if snap.closed then
        Encode.object [ ( "closed", Encode.int 1 ) ]

    else
        Encode.object
            [ ( "e", Encode.string snap.e )
            , ( "s", Encode.int snap.s )
            , ( "tk", Encode.string snap.tk )
            , ( "pl", Encode.list encodeSeat snap.pl )
            , ( "top", Encode.list encodeCardArr snap.top )
            , ( "cn", Encode.int snap.cn )
            , ( "bu", Encode.int snap.bu )
            , ( "cl", Encode.string snap.cl )
            , ( "hot", Encode.bool snap.hot )
            , ( "bd", Encode.list Encode.string snap.bd )
            , ( "lg", Encode.list Encode.string snap.lg )
            , ( "tu", Encode.int snap.tu )
            , ( "w", Encode.int snap.w )
            , ( "ws", Encode.string snap.ws )
            , ( "tl", Encode.float snap.tl )
            , ( "x", Encode.int snap.x )
            , ( "te"
              , Encode.int
                    (if snap.te then
                        1

                     else
                        0
                    )
              )
            , ( "ph", Encode.string snap.ph )
            , ( "ov"
              , Encode.int
                    (if snap.ov then
                        1

                     else
                        0
                    )
              )
            , ( "pa"
              , Encode.int
                    (if snap.pa then
                        1

                     else
                        0
                    )
              )
            , ( "pz", Encode.string snap.pz )
            , ( "pi", Encode.int snap.pi )
            , ( "md"
              , Encode.int
                    (if snap.md then
                        1

                     else
                        0
                    )
              )
            , ( "pr"
              , case snap.pr of
                    Just p ->
                        encodePrompt p

                    Nothing ->
                        Encode.null
              )
            , ( "cd"
              , case snap.cd of
                    Just c ->
                        encodeCountdown c

                    Nothing ->
                        Encode.null
              )
            , ( "go"
              , case snap.go of
                    Just g ->
                        encodeGo g

                    Nothing ->
                        Encode.null
              )
            , ( "fx", Encode.list encodeFx snap.fx )
            ]


encodeAction : Action -> Encode.Value
encodeAction act =
    case act of
        Hi ->
            Encode.object [ ( "k", Encode.string "hi" ) ]

        Tap seq ->
            Encode.object [ ( "k", Encode.string "tap" ), ( "s", Encode.int seq ) ]

        Pick p ->
            Encode.object [ ( "k", Encode.string "pick" ), ( "p", Encode.int p ) ]

        Reg x ->
            Encode.object [ ( "k", Encode.string "reg" ), ( "x", Encode.int x ) ]

        Swap a b ->
            Encode.object [ ( "k", Encode.string "swap" ), ( "a", Encode.int a ), ( "b", Encode.int b ) ]

        Done ->
            Encode.object [ ( "k", Encode.string "done" ) ]

        Pause ->
            Encode.object [ ( "k", Encode.string "pause" ) ]

        Resume ->
            Encode.object [ ( "k", Encode.string "resume" ) ]

        Auto on ->
            Encode.object [ ( "k", Encode.string "auto" ), ( "on", Encode.bool on ) ]

        Ord x ->
            Encode.object [ ( "k", Encode.string "ord" ), ( "x", Encode.int x ) ]

        OrdReset ->
            Encode.object [ ( "k", Encode.string "ordreset" ) ]



-- DECODE


flag01 : Decoder Bool
flag01 =
    Decode.oneOf
        [ Decode.bool
        , Decode.int |> Decode.map (\n -> n /= 0)
        , Decode.string
            |> Decode.andThen
                (\s ->
                    case s of
                        "1" ->
                            Decode.succeed True

                        "0" ->
                            Decode.succeed False

                        _ ->
                            Decode.fail "expected 0/1 flag"
                )
        ]


decodeCardArr : Decoder CardArr
decodeCardArr =
    Decode.map4 CardArr
        (Decode.index 0 Decode.int)
        (Decode.index 1 Decode.string)
        (Decode.index 2 Decode.string)
        (Decode.index 3 flag01)


decodeSeat : Decoder SeatView
decodeSeat =
    Decode.map5 SeatView
        (Decode.field "n" Decode.string)
        (Decode.field "c" Decode.int)
        (Decode.oneOf [ Decode.field "cpu" flag01, Decode.succeed False ])
        (Decode.oneOf
            [ Decode.field "pe" (Decode.nullable Decode.string)
            , Decode.succeed Nothing
            ]
        )
        (Decode.oneOf [ Decode.field "au" flag01, Decode.succeed False ])


decodeNamedCard : Decoder ( CardArr, String )
decodeNamedCard =
    Decode.map2 Tuple.pair
        (Decode.map4 CardArr
            (Decode.index 0 Decode.int)
            (Decode.index 1 Decode.string)
            (Decode.index 2 Decode.string)
            (Decode.index 3 flag01)
        )
        (Decode.index 4 Decode.string)


decodePrompt : Decoder PromptView
decodePrompt =
    Decode.field "k" Decode.string
        |> Decode.andThen
            (\k ->
                case k of
                    "swap" ->
                        Decode.map3
                            (\seat el ex -> PromptSwap { seat = seat, el = el, ex = ex })
                            (Decode.field "seat" Decode.int)
                            (Decode.field "el" (Decode.list Decode.int))
                            (Decode.oneOf [ Decode.field "ex" (Decode.list Decode.string), Decode.succeed [] ])

                    "reg" ->
                        Decode.map3
                            (\seat kk stage ->
                                Decode.map2
                                    (\pick cardsOrd ->
                                        let
                                            ( cards, ord ) =
                                                cardsOrd
                                        in
                                        PromptReg
                                            { seat = seat
                                            , kk = kk
                                            , stage = stage
                                            , tn = pick.tn
                                            , tc = pick.tc
                                            , left = pick.left
                                            , got = pick.got
                                            , ti = pick.ti
                                            , nt = pick.nt
                                            , cards = cards
                                            , ord = ord
                                            }
                                    )
                                    (Decode.map6
                                        (\tn tc left got ti nt ->
                                            { tn = tn, tc = tc, left = left, got = got, ti = ti, nt = nt }
                                        )
                                        (Decode.maybe (Decode.field "tn" Decode.string))
                                        (Decode.maybe (Decode.field "tc" Decode.int))
                                        (Decode.maybe (Decode.field "left" Decode.int))
                                        (Decode.maybe (Decode.field "got" Decode.int))
                                        (Decode.maybe (Decode.field "ti" Decode.int))
                                        (Decode.maybe (Decode.field "nt" Decode.int))
                                    )
                                    (Decode.map2 Tuple.pair
                                        (Decode.oneOf [ Decode.field "cards" (Decode.list decodeNamedCard), Decode.succeed [] ])
                                        (Decode.oneOf [ Decode.field "ord" (Decode.list Decode.int), Decode.succeed [] ])
                                    )
                            )
                            (Decode.field "seat" Decode.int)
                            (Decode.field "kk" Decode.int)
                            (Decode.field "stage" Decode.string)
                            |> Decode.andThen identity

                    _ ->
                        Decode.fail ("unknown prompt k=" ++ k)
            )


decodeFx : Decoder FxEvent
decodeFx =
    Decode.field "t" Decode.string
        |> Decode.andThen
            (\t ->
                case t of
                    "sfx" ->
                        Decode.map Sfx (Decode.field "k" Decode.string)

                    "buzz" ->
                        Decode.map Buzz (Decode.field "ms" Decode.int)

                    "take" ->
                        Decode.map3 Take
                            (Decode.field "o" Decode.int)
                            (Decode.field "n" Decode.int)
                            (Decode.oneOf [ Decode.field "big" Decode.int, Decode.succeed 0 ])

                    "shout" ->
                        Decode.map Shout (Decode.field "w" Decode.string)

                    "toast" ->
                        Decode.map2 Toast
                            (Decode.field "b" Decode.string)
                            (Decode.oneOf [ Decode.field "s" Decode.string, Decode.succeed "" ])

                    _ ->
                        Decode.map UnknownFx Decode.value
            )


decodeCountdown : Decoder Countdown
decodeCountdown =
    Decode.map3 Countdown
        (Decode.field "k" Decode.string)
        (Decode.field "ms" Decode.float)
        (Decode.field "s" Decode.int)


decodeGo : Decoder GoView
decodeGo =
    Decode.map3 GoView
        (Decode.field "w" Decode.string)
        (Decode.oneOf [ Decode.field "rank" (Decode.list Decode.string), Decode.succeed [] ])
        (Decode.oneOf [ Decode.field "st" Decode.string, Decode.succeed "" ])


decodeOpenSnapshot : Decoder Snapshot
decodeOpenSnapshot =
    Decode.succeed
        (\e s tk pl top cn bu cl hot bd lg tu w ws tl x te ph ov pa pz pi md pr cd go fx ->
            { closed = False
            , e = e
            , s = s
            , tk = tk
            , pl = pl
            , top = top
            , cn = cn
            , bu = bu
            , cl = cl
            , hot = hot
            , bd = bd
            , lg = lg
            , tu = tu
            , w = w
            , ws = ws
            , tl = tl
            , x = x
            , te = te
            , ph = ph
            , ov = ov
            , pa = pa
            , pz = pz
            , pi = pi
            , md = md
            , pr = pr
            , cd = cd
            , go = go
            , fx = fx
            }
        )
        |> andMap (Decode.field "e" Decode.string)
        |> andMap (Decode.field "s" Decode.int)
        |> andMap (Decode.oneOf [ Decode.field "tk" Decode.string, Decode.succeed "norm" ])
        |> andMap (Decode.field "pl" (Decode.list decodeSeat))
        |> andMap (Decode.oneOf [ Decode.field "top" (Decode.list decodeCardArr), Decode.succeed [] ])
        |> andMap (Decode.oneOf [ Decode.field "cn" Decode.int, Decode.succeed 0 ])
        |> andMap (Decode.oneOf [ Decode.field "bu" Decode.int, Decode.succeed 0 ])
        |> andMap (Decode.oneOf [ Decode.field "cl" Decode.string, Decode.succeed "" ])
        |> andMap (Decode.oneOf [ Decode.field "hot" Decode.bool, Decode.succeed False ])
        |> andMap (Decode.oneOf [ Decode.field "bd" (Decode.list Decode.string), Decode.succeed [] ])
        |> andMap (Decode.oneOf [ Decode.field "lg" (Decode.list Decode.string), Decode.succeed [] ])
        |> andMap (Decode.oneOf [ Decode.field "tu" Decode.int, Decode.succeed -1 ])
        |> andMap (Decode.oneOf [ Decode.field "w" Decode.int, Decode.succeed -1 ])
        |> andMap (Decode.oneOf [ Decode.field "ws" Decode.string, Decode.succeed "" ])
        |> andMap (Decode.oneOf [ Decode.field "tl" Decode.float, Decode.succeed 0 ])
        |> andMap (Decode.oneOf [ Decode.field "x" Decode.int, Decode.succeed 0 ])
        |> andMap (Decode.oneOf [ Decode.field "te" flag01, Decode.succeed False ])
        |> andMap (Decode.oneOf [ Decode.field "ph" Decode.string, Decode.succeed "play" ])
        |> andMap (Decode.oneOf [ Decode.field "ov" flag01, Decode.succeed False ])
        |> andMap (Decode.oneOf [ Decode.field "pa" flag01, Decode.succeed False ])
        |> andMap (Decode.oneOf [ Decode.field "pz" Decode.string, Decode.succeed "" ])
        |> andMap (Decode.oneOf [ Decode.field "pi" Decode.int, Decode.succeed -1 ])
        |> andMap (Decode.oneOf [ Decode.field "md" flag01, Decode.succeed False ])
        |> andMap (Decode.oneOf [ Decode.field "pr" (Decode.nullable decodePrompt), Decode.succeed Nothing ])
        |> andMap (Decode.oneOf [ Decode.field "cd" (Decode.nullable decodeCountdown), Decode.succeed Nothing ])
        |> andMap (Decode.oneOf [ Decode.field "go" (Decode.nullable decodeGo), Decode.succeed Nothing ])
        |> andMap (Decode.oneOf [ Decode.field "fx" (Decode.list decodeFx), Decode.succeed [] ])


andMap : Decoder a -> Decoder (a -> b) -> Decoder b
andMap =
    Decode.map2 (|>)


decodeSnapshot : Decoder Snapshot
decodeSnapshot =
    Decode.oneOf
        [ Decode.field "closed" flag01
            |> Decode.andThen
                (\c ->
                    if c then
                        Decode.succeed { emptySnapshot | closed = True }

                    else
                        decodeOpenSnapshot
                )
        , decodeOpenSnapshot
        ]


decodeAction : Decoder Action
decodeAction =
    Decode.field "k" Decode.string
        |> Decode.andThen
            (\k ->
                case k of
                    "hi" ->
                        Decode.succeed Hi

                    "tap" ->
                        Decode.map Tap (Decode.oneOf [ Decode.field "s" Decode.int, Decode.succeed 0 ])

                    "pick" ->
                        Decode.map Pick (Decode.field "p" Decode.int)

                    "reg" ->
                        Decode.map Reg (Decode.field "x" Decode.int)

                    "swap" ->
                        Decode.map2 Swap (Decode.field "a" Decode.int) (Decode.field "b" Decode.int)

                    "done" ->
                        Decode.succeed Done

                    "pause" ->
                        Decode.succeed Pause

                    "resume" ->
                        Decode.succeed Resume

                    "auto" ->
                        Decode.map Auto (Decode.field "on" Decode.bool)

                    "ord" ->
                        Decode.map Ord (Decode.field "x" Decode.int)

                    "ordreset" ->
                        Decode.succeed OrdReset

                    _ ->
                        Decode.fail ("unknown act k=" ++ k)
            )



-- TRIM


trimSnapshot : Snapshot -> Snapshot
trimSnapshot snap =
    if snap.closed then
        snap

    else
        let
            encoded =
                Encode.encode 0 (encodeSnapshot snap)
        in
        if String.length encoded <= maxWireBytes then
            snap

        else
            { snap
                | lg = List.take 1 snap.lg
                , fx =
                    snap.fx
                        |> List.filter
                            (\fx ->
                                case fx of
                                    Sfx _ ->
                                        False

                                    _ ->
                                        True
                            )
                        |> List.reverse
                        |> List.take 3
                        |> List.reverse
            }
