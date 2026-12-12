module Fx.Overlay exposing
    ( Overlay
    , emptyOverlay
    , hasOverlayVisual
    , mergeFxOverlay
    , overlayClearMs
    , overlayFrom
    )

{-| FX overlay state + merge / clear policy.
-}

import Fx exposing (Fx(..), TakeInfo, ToastInfo)
import Fx.Timing as Timing
import Settings exposing (Speed)


type alias Overlay =
    { toast : Maybe ToastInfo
    , shout : Maybe String
    , take : Maybe TakeInfo
    , jackpot : Maybe Int
    }


emptyOverlay : Overlay
emptyOverlay =
    { toast = Nothing, shout = Nothing, take = Nothing, jackpot = Nothing }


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


hasOverlayVisual : Overlay -> Bool
hasOverlayVisual o =
    o.toast /= Nothing || o.shout /= Nothing || o.take /= Nothing || o.jackpot /= Nothing


mergeFxOverlay : Overlay -> Overlay -> Overlay
mergeFxOverlay incoming current =
    if not (hasOverlayVisual incoming) then
        current

    else
        { toast =
            case incoming.toast of
                Just t ->
                    Just t

                Nothing ->
                    current.toast
        , shout =
            case incoming.shout of
                Just w ->
                    Just w

                Nothing ->
                    current.shout
        , take =
            case incoming.take of
                Just t ->
                    Just t

                Nothing ->
                    current.take
        , jackpot =
            case incoming.jackpot of
                Just lv ->
                    Just lv

                Nothing ->
                    current.jackpot
        }


overlayClearMs : Speed -> Overlay -> Int
overlayClearMs tk overlay =
    let
        showMs =
            max (Timing.tkMs tk).show
                (if overlay.shout /= Nothing then
                    1350

                 else
                    0
                )

        takeMs =
            case overlay.take of
                Just t ->
                    Timing.scheduleHold tk [ Take t ]

                Nothing ->
                    0

        jackpotMs =
            if overlay.jackpot /= Nothing then
                2100

            else
                0
    in
    max showMs (max takeMs jackpotMs)
