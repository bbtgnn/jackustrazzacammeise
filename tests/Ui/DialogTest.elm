module Ui.DialogTest exposing (tests)

import Expect
import Test exposing (Test, describe, test)
import Ui.Dialog as Dialog
import Ui.Focus as Focus


tests : Test
tests =
    describe "Ui.Dialog / Ui.Focus"
        [ test "dialogSpec sets role, aria-modal, labelledby, focus id" <|
            \_ ->
                let
                    d =
                        Dialog.dialogSpec "prompt-title"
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
                    [ \_ -> Expect.equal "Carta 1" (Dialog.regBackLabel 0)
                    , \_ -> Expect.equal "Carta 3" (Dialog.regBackLabel 2)
                    ]
                    ()
        , test "swapDeckLabel names seat and pressed state copy stays simple" <|
            \_ ->
                Expect.equal "Scambia mazzo di Tu" (Dialog.swapDeckLabel "Tu")
        , test "pauseFocusRestore and promptFocusRestore are stable ids" <|
            \_ ->
                Expect.all
                    [ \_ -> Expect.equal "pause" Focus.pauseFocusRestore
                    , \_ -> Expect.equal "act" Focus.promptFocusRestore
                    ]
                    ()
        ]
