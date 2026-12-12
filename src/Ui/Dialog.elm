module Ui.Dialog exposing
    ( DialogSpec
    , dialogAttrs
    , dialogSpec
    , dialogTitle
    , regBackLabel
    , swapDeckLabel
    )

{-| Pure dialog a11y attribute builders for Prompt / pause overlays.
-}

import Anim.Engine.Transition as Transition
import Html exposing (Attribute, Html, h2, text)
import Html.Attributes as Attr


type alias DialogSpec =
    { role : String
    , ariaModal : String
    , ariaLabelledby : String
    , focusId : String
    }


{-| Oracle-style modal: `role=dialog`, `aria-modal`, labelled by heading id.
Focus moves to the heading id on open.
-}
dialogSpec : String -> DialogSpec
dialogSpec titleId =
    { role = "dialog"
    , ariaModal = "true"
    , ariaLabelledby = titleId
    , focusId = titleId
    }


{-| 1-based covered-card label for Regolamento pick backs.
-}
regBackLabel : Int -> String
regBackLabel idx =
    "Carta " ++ String.fromInt (idx + 1)


{-| Accessible name for a Jack swap deck toggle.
-}
swapDeckLabel : String -> String
swapDeckLabel seat =
    "Scambia mazzo di " ++ seat


dialogAttrs : Transition.AnimState -> (Transition.AnimMsg -> msg) -> DialogSpec -> List (Attribute msg)
dialogAttrs motion toMotionMsg d =
    [ Attr.class "modal"
    , Attr.attribute "role" d.role
    , Attr.attribute "aria-modal" d.ariaModal
    , Attr.attribute "aria-labelledby" d.ariaLabelledby
    ]
        ++ Transition.attributes "modal" motion
        ++ Transition.events toMotionMsg


dialogTitle : DialogSpec -> String -> Html msg
dialogTitle d label =
    h2 [ Attr.id d.ariaLabelledby, Attr.tabindex -1 ] [ text label ]
