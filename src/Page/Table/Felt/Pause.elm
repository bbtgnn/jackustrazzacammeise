module Page.Table.Felt.Pause exposing (viewPause)

{-| Pause / menu overlays for host-local and guest.
-}

import Html exposing (Html, button, div, p, span, text)
import Html.Attributes as Attr
import Html.Events as Events
import Page.Table.Felt.Chrome exposing (Config, PauseChrome(..), State)
import Ui.Countdown as Countdown
import Ui.Dialog as Dialog
import Ui.Seg as Seg


viewPause : Config msg -> State -> Html msg
viewPause cfg state =
    case state.pause of
        NoPause ->
            text ""

        HostLocalPause ->
            let
                d =
                    Dialog.dialogSpec "pause-title"
            in
            div [ Attr.class "ov" ]
                [ div (Dialog.dialogAttrs cfg.motion cfg.motionMsg d)
                    [ Dialog.dialogTitle d "Pausa"
                    , Countdown.afkModalBar state.afkLeft
                    , p [] [ text "La pausa dura al massimo 10 secondi: poi si riparte." ]
                    , Seg.speedSeg "Velocità della CPU" cfg.settings.speed cfg.setSpeed
                    , div [ Attr.class "opt" ]
                        [ span [] [ text "Autoplay" ]
                        , div [ Attr.class "seg" ]
                            [ Seg.segBool False "Tocchi tu" (not cfg.settings.auto) (cfg.setAuto False)
                            , Seg.segBool True "Automatico" cfg.settings.auto (cfg.setAuto True)
                            ]
                        ]
                    , div [ Attr.class "row" ]
                        [ button
                            [ Attr.type_ "button"
                            , Attr.class "big"
                            , Events.onClick cfg.onResume
                            ]
                            [ text "Riprendi" ]
                        , button
                            [ Attr.type_ "button"
                            , Attr.class "ghost"
                            , Events.onClick cfg.onLeave
                            ]
                            [ text "Esci dalla partita" ]
                        ]
                    ]
                ]

        GuestPaused g ->
            let
                d =
                    Dialog.dialogSpec "pause-title"
            in
            div [ Attr.class "ov" ]
                [ div (Dialog.dialogAttrs cfg.motion cfg.motionMsg d)
                    [ Dialog.dialogTitle d "Pausa"
                    , p [] [ text g.message ]
                    , if g.canResume then
                        button
                            [ Attr.type_ "button"
                            , Attr.class "big"
                            , Events.onClick cfg.onResume
                            ]
                            [ text "Riprendi" ]

                      else
                        text ""
                    ]
                ]

        GuestMenu g ->
            let
                d =
                    Dialog.dialogSpec "pause-title"
            in
            div [ Attr.class "ov" ]
                [ div (Dialog.dialogAttrs cfg.motion cfg.motionMsg d)
                    [ Dialog.dialogTitle d "Menu"
                    , case g.autoplay of
                        Just au ->
                            div [ Attr.class "opt" ]
                                [ span [] [ text "Autoplay" ]
                                , div [ Attr.class "seg" ]
                                    [ Seg.segBool False "Tocchi tu" (not au) (cfg.setAuto False)
                                    , Seg.segBool True "Automatico" au (cfg.setAuto True)
                                    ]
                                ]

                        Nothing ->
                            text ""
                    , p [] [ text "La pausa dura al massimo 10 secondi. Se esci dal tavolo, al tuo posto gioca la CPU." ]
                    , div [ Attr.class "row" ]
                        ((case g.autoplay of
                            Just _ ->
                                [ button
                                    [ Attr.type_ "button"
                                    , Attr.class "big alt"
                                    , Events.onClick cfg.onRequestPause
                                    ]
                                    [ text "Pausa" ]
                                ]

                            Nothing ->
                                []
                         )
                            ++ [ button
                                    [ Attr.type_ "button"
                                    , Attr.class "big"
                                    , Events.onClick cfg.onDismissMenu
                                    ]
                                    [ text "Resta" ]
                               , button
                                    [ Attr.type_ "button"
                                    , Attr.class "ghost"
                                    , Events.onClick cfg.onLeave
                                    ]
                                    [ text "Esci dal tavolo" ]
                               ]
                        )
                    ]
                ]
