module LocalUi exposing (tests)

import Expect
import Local.Ui as Ui
import Test exposing (Test, describe, test)


tests : Test
tests =
    describe "Local.Ui dialog a11y helpers"
        [ test "dialogSpec sets role, aria-modal, labelledby, focus id" <|
            \_ ->
                let
                    d =
                        Ui.dialogSpec "prompt-title"
                in
                Expect.all
                    [ \_ -> Expect.equal "dialog" d.role
                    , \_ -> Expect.equal "true" d.ariaModal
                    , \_ -> Expect.equal "prompt-title" d.ariaLabelledby
                    , \_ -> Expect.equal "prompt-title" d.focusId
                    ]
                    ()
        , test "regBackLabel is 1-based Carta N" <|
            \_ ->
                Expect.all
                    [ \_ -> Expect.equal "Carta 1" (Ui.regBackLabel 0)
                    , \_ -> Expect.equal "Carta 3" (Ui.regBackLabel 2)
                    ]
                    ()
        , test "swapDeckLabel names seat and pressed state copy stays simple" <|
            \_ ->
                Expect.equal "Scambia mazzo di Tu" (Ui.swapDeckLabel "Tu")
        , test "pauseFocusRestore and promptFocusRestore are stable ids" <|
            \_ ->
                Expect.all
                    [ \_ -> Expect.equal "pause" Ui.pauseFocusRestore
                    , \_ -> Expect.equal "act" Ui.promptFocusRestore
                    ]
                    ()
        ]
