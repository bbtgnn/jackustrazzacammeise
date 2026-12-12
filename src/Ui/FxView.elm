module Ui.FxView exposing (FxChrome, fxOverlays)

{-| Toast / shout / jackpot / spark FX overlays (single FxChrome).
-}

import Anim.Engine.Transition as Transition
import Fx.Overlay exposing (Overlay)
import Fx.Timing as Timing
import Html exposing (Html, b, div, span, text)
import Html.Attributes as Attr
import Settings exposing (Speed)


type alias FxChrome =
    { fxOverlay : Overlay
    , motion : Transition.AnimState
    , reducedMotion : Bool
    , settingsTk : Speed
    }


fxOverlays : FxChrome -> (Transition.AnimMsg -> msg) -> Html msg
fxOverlays chrome toMotionMsg =
    div []
        [ case chrome.fxOverlay.toast of
            Just t ->
                div
                    (Attr.classList [ ( "toast", True ), ( "on", True ) ]
                        :: Attr.attribute "aria-live" "assertive"
                        :: Transition.attributes "toast" chrome.motion
                        ++ Transition.events toMotionMsg
                    )
                    [ b [] (toastLetters t.big 35)
                    , if String.isEmpty t.sub then
                        text ""

                      else
                        Html.node "em" [] [ text t.sub ]
                    ]

            Nothing ->
                text ""
        , case chrome.fxOverlay.shout of
            Just w ->
                case shoutSpec w of
                    Just ( label, cls ) ->
                        div
                            (Attr.class ("sh " ++ cls)
                                :: Transition.attributes "shout" chrome.motion
                                ++ Transition.events toMotionMsg
                            )
                            [ div [ Attr.class "rays" ] []
                            , div [ Attr.class "tx" ]
                                (toastLetters label
                                    (if cls == "c" then
                                        24

                                     else
                                        60
                                    )
                                )
                            ]

                    Nothing ->
                        text ""

            Nothing ->
                text ""
        , case chrome.fxOverlay.jackpot of
            Just lv ->
                div
                    [ Attr.classList
                        [ ( "jp", True )
                        , ( "gold", lv > 1 )
                        ]
                    ]
                    (jackpotLetters
                        (if lv > 1 then
                            "MAZZETTO D'ORO!"

                         else
                            "BEL MAZZETTO!"
                        )
                        45
                        (if lv > 1 then
                            Just jackpotRainbow

                         else
                            Nothing
                        )
                    )

            Nothing ->
                text ""
        , div [] (sparkNodes chrome)
        ]


sparkNodes : FxChrome -> List (Html msg)
sparkNodes chrome =
    let
        fromJackpot =
            case chrome.fxOverlay.jackpot of
                Just lv ->
                    if Timing.jackpotParticlesEnabled chrome.reducedMotion then
                        Just (Timing.jackpotSparkSpec lv)

                    else
                        Nothing

                Nothing ->
                    Nothing

        fromShout =
            case chrome.fxOverlay.shout of
                Just w ->
                    if Timing.sparksEnabled chrome.reducedMotion then
                        Timing.shoutSparkSpec w

                    else
                        Nothing

                Nothing ->
                    Nothing

        spec =
            case fromJackpot of
                Just s ->
                    Just s

                Nothing ->
                    fromShout
    in
    case spec of
        Nothing ->
            []

        Just s ->
            List.range 0 (s.n - 1)
                |> List.map (sparkNode s.colors)


sparkNode : List String -> Int -> Html msg
sparkNode colors k =
    let
        angle =
            turns (toFloat k * 0.6180339887)

        radius =
            90 + toFloat (modBy 5 k) * 26

        dx =
            cos angle * radius

        dy =
            sin angle * radius * 0.7

        dur =
            700 + modBy 5 k * 100

        rot =
            modBy 200 (k * 37)

        color =
            case List.drop (modBy (max 1 (List.length colors)) k) colors of
                c :: _ ->
                    c

                [] ->
                    "#ffe066"

        glyph =
            if modBy 3 k == 0 then
                "★"

            else
                "✦"
    in
    span
        [ Attr.class "star"
        , Attr.style "color" color
        , Attr.style "font-size" (String.fromInt (10 + modBy 16 k) ++ "px")
        , Attr.style "--dx" (String.fromFloat dx ++ "px")
        , Attr.style "--dy" (String.fromFloat dy ++ "px")
        , Attr.style "--dur" (String.fromInt dur ++ "ms")
        , Attr.style "--rot" (String.fromInt rot ++ "deg")
        ]
        [ text glyph ]


jackpotRainbow : List String
jackpotRainbow =
    [ "#ffe066", "#ff8a3d", "#ff5c8a", "#c77dff", "#4fc3ff", "#7ee081" ]


jackpotLetters : String -> Int -> Maybe (List String) -> List (Html msg)
jackpotLetters s step colors =
    String.toList s
        |> List.indexedMap
            (\k ch ->
                if ch == ' ' then
                    span [ Attr.class "sp" ] [ text " " ]

                else
                    let
                        colorStyle =
                            case colors of
                                Just cols ->
                                    case List.drop (modBy (max 1 (List.length cols)) k) cols of
                                        c :: _ ->
                                            [ Attr.style "color" c ]

                                        [] ->
                                            []

                                Nothing ->
                                    []
                    in
                    span
                        ([ Attr.style "--d" (String.fromInt (k * step) ++ "ms")
                         , Attr.style "--k" (String.fromInt k)
                         ]
                            ++ colorStyle
                        )
                        [ text (String.fromChar ch) ]
            )


toastLetters : String -> Int -> List (Html msg)
toastLetters s step =
    String.toList s
        |> List.indexedMap
            (\k ch ->
                if ch == ' ' then
                    span [ Attr.class "sp" ] [ text " " ]

                else
                    span
                        [ Attr.style "--d" (String.fromInt (k * step) ++ "ms")
                        , Attr.style "--k" (String.fromInt k)
                        ]
                        [ text (String.fromChar ch) ]
            )


shoutSpec : String -> Maybe ( String, String )
shoutSpec w =
    case w of
        "culo" ->
            Just ( "PIGLIATO 'NTO CULU", "c" )

        "papi" ->
            Just ( "PAPI", "p" )

        "mama" ->
            Just ( "MAMACITA", "m" )

        "dead" ->
            Just ( "DEATH PEOPLE", "d" )

        _ ->
            Nothing
