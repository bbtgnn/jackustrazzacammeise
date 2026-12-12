module Fx.Timing exposing
    ( Pct
    , SparkSpec
    , TkMs
    , jackpotParticlesEnabled
    , jackpotSparkSpec
    , pilePct
    , reducedMotionSkips
    , scheduleHold
    , seatPct
    , shoutSparkSpec
    , sparksEnabled
    , takeFlyEnabled
    , tkMs
    )

{-| FX timings, reduced-motion policy, seat/pile percents, spark specs.
-}

import Fx exposing (Fx(..))
import Settings exposing (Speed(..))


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
