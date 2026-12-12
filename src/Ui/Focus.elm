module Ui.Focus exposing
    ( pauseFocusRestore
    , promptFocusRestore
    )

{-| Focus restore ids when Prompt / pause overlays close.
-}


{-| Restore focus to the pause control when the pause dialog closes.
-}
pauseFocusRestore : String
pauseFocusRestore =
    "pause"


{-| Restore focus to the act button when a Prompt dialog closes.
-}
promptFocusRestore : String
promptFocusRestore =
    "act"
