module Ui.Dialog exposing
    ( DialogSpec
    , dialogSpec
    , regBackLabel
    , swapDeckLabel
    )

{-| Pure dialog a11y attribute builders for Prompt / pause overlays.
-}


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
