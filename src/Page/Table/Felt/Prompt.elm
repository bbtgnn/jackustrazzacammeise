module Page.Table.Felt.Prompt exposing (viewPrompt)

{-| Prompt dialogs: regolamento pick/play and Jack swap.
-}

import Html exposing (Html, b, button, div, p, small, span, text)
import Html.Attributes as Attr
import Html.Events as Events
import Page.Table.Felt.Chrome exposing (Config, PromptChrome(..), State)
import Page.Table.Felt.Pile as Pile
import Ui.Countdown as Countdown
import Ui.Dialog as Dialog


viewPrompt : Config msg -> State -> Html msg
viewPrompt cfg state =
    case state.prompt of
        Nothing ->
            text ""

        Just (ChromeRegPick spec) ->
            let
                d =
                    Dialog.dialogSpec "prompt-rg-title"
            in
            div [ Attr.class "ov" ]
                [ div (Dialog.dialogAttrs cfg.motion cfg.motionMsg d)
                    [ Dialog.dialogTitle d "Carta Regolamento"
                    , if spec.showAfk then
                        Countdown.afkModalBar state.afkLeft

                      else
                        text ""
                    , div []
                        [ p []
                            [ text ("Pesca da " ++ spec.targetName ++ spec.leftLabel) ]
                        , div [ Attr.class "backs" ]
                            (List.range 0 (spec.deckLen - 1)
                                |> List.map
                                    (\idx ->
                                        button
                                            [ Attr.type_ "button"
                                            , Attr.class "bk"
                                            , Attr.attribute "aria-label" (Dialog.regBackLabel idx)
                                            , Events.onClick (cfg.onPickTarget idx)
                                            ]
                                            [ small [] [ text (String.fromInt (idx + 1)) ] ]
                                    )
                            )
                        ]
                    ]
                ]

        Just (ChromeRegPlay spec) ->
            let
                d =
                    Dialog.dialogSpec "prompt-rg-title"
            in
            div [ Attr.class "ov" ]
                [ div (Dialog.dialogAttrs cfg.motion cfg.motionMsg d)
                    [ Dialog.dialogTitle d "Carta Regolamento"
                    , if spec.showAfk then
                        Countdown.afkModalBar state.afkLeft

                      else
                        text ""
                    , div []
                        [ p [] [ text "Scegli quale carta giocare" ]
                        , div [ Attr.class "pick" ]
                            (List.indexedMap
                                (\idx ( card, from ) ->
                                    button
                                        [ Attr.type_ "button"
                                        , Attr.class "pk"
                                        , Attr.attribute "aria-label" ("Gioca carta da " ++ from)
                                        , Events.onClick (cfg.onPlayDrawn idx)
                                        ]
                                        [ Pile.viewCard Nothing card 0
                                        , small [] [ text from ]
                                        ]
                                )
                                spec.cards
                            )
                        ]
                    ]
                ]

        Just (ChromeSwap spec) ->
            let
                d =
                    Dialog.dialogSpec "prompt-swap-title"
            in
            div [ Attr.class "ov" ]
                [ div (Dialog.dialogAttrs cfg.motion cfg.motionMsg d)
                    [ Dialog.dialogTitle d "Jack Rosso"
                    , if spec.showAfk then
                        Countdown.afkModalBar state.afkLeft

                      else
                        text ""
                    , p [] [ text "Tocca due mazzi per scambiarli, poi Fatto." ]
                    , div [ Attr.class "sw" ]
                        (List.map
                            (\j ->
                                let
                                    selected =
                                        state.swapSel == Just j.index
                                in
                                button
                                    [ Attr.type_ "button"
                                    , Attr.classList [ ( "swb", True ), ( "sel", selected ) ]
                                    , Attr.attribute "aria-label" (Dialog.swapDeckLabel j.name)
                                    , Attr.attribute "aria-pressed"
                                        (if selected then
                                            "true"

                                         else
                                            "false"
                                        )
                                    , Events.onClick (cfg.onSwapToggle j.index)
                                    ]
                                    [ span [] [ text j.name ]
                                    , b [] [ text (String.fromInt j.count) ]
                                    ]
                            )
                            spec.eligible
                        )
                    , button
                        [ Attr.type_ "button"
                        , Attr.class "big"
                        , Events.onClick cfg.onSwapFinish
                        ]
                        [ text "Fatto" ]
                    ]
                ]
