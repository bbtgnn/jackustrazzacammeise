module Page.Table.Shared exposing
    ( afkCountdownBar
    , afkModalBar
    , bumpModal
    , bumpShout
    , bumpToast
    , dialogAttrs
    , dialogTitle
    , fxOverlays
    , segBool
    , speedSeg
    , takeFlyNodes
    , viewCard
    , viewCardArr
    )

{-| Shared card / FX / dialog Html helpers — no Model.
-}

import Anim.Engine.Transition as Transition
import Anim.Property.Opacity as Opacity
import Anim.Property.Scale as Scale
import Domain.Match as Match
import Html exposing (Attribute, Html, b, button, div, h2, span, text)
import Html as Html
import Html.Attributes as Attr
import Html.Events as Events
import Local.Fx as Fx
import Local.Session as Session
import Local.Settings exposing (Speed(..))
import Local.Ui as Ui
import Online.Protocol as Protocol



-- Speed / bool segments (Setup + pause menus)


speedSeg : String -> Speed -> (Speed -> msg) -> Html msg
speedSeg title current toMsg =
    div [ Attr.class "opt" ]
        [ span [] [ text title ]
        , div [ Attr.class "seg" ]
            [ segSpeed Slow "Lenta" current toMsg
            , segSpeed Norm "Normale" current toMsg
            , segSpeed Fast "Veloce" current toMsg
            ]
        ]


segSpeed : Speed -> String -> Speed -> (Speed -> msg) -> Html msg
segSpeed v label current toMsg =
    button
        [ Attr.type_ "button"
        , Attr.attribute "aria-pressed"
            (if v == current then
                "true"

             else
                "false"
            )
        , Events.onClick (toMsg v)
        ]
        [ text label ]


segBool : Bool -> String -> Bool -> msg -> Html msg
segBool _ label pressed msg =
    button
        [ Attr.type_ "button"
        , Attr.attribute "aria-pressed"
            (if pressed then
                "true"

             else
                "false"
            )
        , Events.onClick msg
        ]
        [ text label ]



-- Dialog / AFK


dialogAttrs : Transition.AnimState -> (Transition.AnimMsg -> msg) -> Ui.DialogSpec -> List (Attribute msg)
dialogAttrs motion toMotionMsg d =
    [ Attr.class "modal"
    , Attr.attribute "role" d.role
    , Attr.attribute "aria-modal" d.ariaModal
    , Attr.attribute "aria-labelledby" d.ariaLabelledby
    ]
        ++ Transition.attributes "modal" motion
        ++ Transition.events toMotionMsg


dialogTitle : Ui.DialogSpec -> String -> Html msg
dialogTitle d label =
    h2 [ Attr.id d.ariaLabelledby, Attr.tabindex -1 ] [ text label ]


afkCountdownBar : Maybe Float -> Html msg
afkCountdownBar afkLeft =
    case afkLeft of
        Nothing ->
            text ""

        Just left ->
            let
                f =
                    Session.afkFraction left (toFloat Match.afkMs)
            in
            b
                [ Attr.class "tb"
                , Attr.attribute "aria-hidden" "true"
                , Attr.style "transform" ("scaleX(" ++ String.fromFloat f ++ ")")
                ]
                []


afkModalBar : Maybe Float -> Html msg
afkModalBar afkLeft =
    case afkLeft of
        Nothing ->
            text ""

        Just _ ->
            div [ Attr.class "mtb" ] [ afkCountdownBar afkLeft ]



-- Cards


viewCard : Maybe Int -> Match.Card -> Int -> Html msg
viewCard slapId c i =
    let
        red =
            c.suit == "♥" || c.suit == "♦"

        slap =
            slapId == Just c.id

        cls =
            String.join " "
                [ "card"
                , "slot"
                , if c.rank == "JK" then
                    "jk"

                  else if c.rank == "RG" then
                    "rg"

                  else if red then
                    "red"

                  else
                    ""
                , if c.special then
                    "sp"

                  else
                    ""
                , if slap then
                    "in"

                  else
                    ""
                ]

        label =
            if c.rank == "JK" then
                "JOLLY"

            else if c.rank == "RG" then
                "§"

            else
                c.rank ++ c.suit
    in
    div
        [ Attr.class cls
        , Attr.style "--o" (String.fromInt i)
        , Attr.style "--r" (String.fromInt (modBy 11 (i * 3) - 5) ++ "deg")
        ]
        [ text label ]


viewCardArr : Maybe Int -> Protocol.CardArr -> Int -> Html msg
viewCardArr slapId c i =
    viewCard slapId { id = c.id, rank = c.r, suit = c.suit, special = c.sp } i



-- Motion bumps (Env.motion)


bumpToast : Transition.AnimState -> Transition.AnimState
bumpToast st =
    Transition.animate st <|
        Transition.for "toast"
            >> Transition.duration 320
            >> Opacity.begin
            >> Opacity.from 0
            >> Opacity.to 1
            >> Opacity.end
            >> Scale.begin
            >> Scale.from 0.6
            >> Scale.to 1
            >> Scale.end


bumpShout : Transition.AnimState -> Transition.AnimState
bumpShout st =
    Transition.animate st <|
        Transition.for "shout"
            >> Transition.duration 420
            >> Opacity.begin
            >> Opacity.from 0
            >> Opacity.to 1
            >> Opacity.end
            >> Scale.begin
            >> Scale.from 0.3
            >> Scale.to 1
            >> Scale.end


bumpModal : Transition.AnimState -> Transition.AnimState
bumpModal st =
    Transition.animate st <|
        Transition.for "modal"
            >> Transition.duration 280
            >> Opacity.begin
            >> Opacity.from 0
            >> Opacity.to 1
            >> Opacity.end
            >> Scale.begin
            >> Scale.from 0.92
            >> Scale.to 1
            >> Scale.end



-- FX overlays


type alias FxChrome =
    { fxOverlay : Fx.Overlay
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
                    if Fx.jackpotParticlesEnabled chrome.reducedMotion then
                        Just (Fx.jackpotSparkSpec lv)

                    else
                        Nothing

                Nothing ->
                    Nothing

        fromShout =
            case chrome.fxOverlay.shout of
                Just w ->
                    if Fx.sparksEnabled chrome.reducedMotion then
                        Fx.shoutSparkSpec w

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


takeFlyNodes : FxChrome -> Int -> Int -> List (Html msg)
takeFlyNodes chrome n me =
    case chrome.fxOverlay.take of
        Nothing ->
            []

        Just t ->
            if not (Fx.takeFlyEnabled chrome.reducedMotion) then
                []

            else
                let
                    target =
                        Fx.seatPct n me t.owner

                    flyMs =
                        (Fx.tkMs chrome.settingsTk).fly

                    count =
                        min 8 (max 1 t.n)
                in
                List.range 0 (count - 1)
                    |> List.map
                        (\k ->
                            div
                                [ Attr.class "fly"
                                , Attr.style "--tx" (String.fromFloat target.x ++ "%")
                                , Attr.style "--ty" (String.fromFloat target.y ++ "%")
                                , Attr.style "--fly" (String.fromInt flyMs ++ "ms")
                                , Attr.style "--d"
                                    (String.fromInt
                                        (round (toFloat (count - 1 - k) * toFloat flyMs * 0.1))
                                        ++ "ms"
                                    )
                                , Attr.style "--rot" (String.fromInt (18 + k * 6) ++ "deg")
                                ]
                                [ div [ Attr.class "dk" ]
                                    [ Html.node "i" [ Attr.style "--k" "0" ] [] ]
                                ]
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
