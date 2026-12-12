module Ui.Countdown exposing (afkCountdownBar, afkModalBar)

{-| AFK countdown chrome for act button and modals.
-}

import Copy
import Domain.Match as Match
import Html exposing (Html, b, div, text)
import Html.Attributes as Attr


afkCountdownBar : Maybe Float -> Html msg
afkCountdownBar afkLeft =
    case afkLeft of
        Nothing ->
            text ""

        Just left ->
            let
                f =
                    Copy.afkFraction left (toFloat Match.afkMs)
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
