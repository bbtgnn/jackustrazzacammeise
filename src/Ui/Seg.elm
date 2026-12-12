module Ui.Seg exposing (segBool, speedSeg)

{-| Speed / bool segment controls for Setup and pause menus.
-}

import Html exposing (Html, button, div, span, text)
import Html.Attributes as Attr
import Html.Events as Events
import Settings exposing (Speed(..))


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
