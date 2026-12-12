module Page.Table.Felt exposing
    ( Config
    , State
    , fromMatch
    , fromSnapshot
    , view
    )

{-| Deep Table felt chrome: one State projection + view for Local / Host / Guest.

Match and Snapshot project inside; adapters only supply chrome inputs + Config msgs.

-}

import Html exposing (Html, button, div, header, li, main_, ol, p, small, span, text)
import Html.Attributes as Attr
import Html.Events as Events
import Page.Table.Felt.Chrome as Chrome
import Page.Table.Felt.FromMatch as FromMatch
import Page.Table.Felt.FromSnapshot as FromSnapshot
import Page.Table.Felt.Pause as Pause
import Page.Table.Felt.Pile as Pile
import Page.Table.Felt.Prompt as Prompt
import Page.Table.Felt.Seat as Seat
import Ui.FxView as FxView


type alias Config msg =
    Chrome.Config msg


type alias State =
    Chrome.State


fromMatch : Chrome.MatchChrome -> State
fromMatch =
    FromMatch.fromMatch


fromSnapshot : Chrome.SnapshotChrome -> State
fromSnapshot =
    FromSnapshot.fromSnapshot


view : Config msg -> State -> Html msg
view cfg state =
    let
        n =
            List.length state.seats

        fxChrome =
            { fxOverlay = state.fxOverlay
            , motion = cfg.motion
            , reducedMotion = cfg.reducedMotion
            , settingsTk = cfg.settings.tk
            }
    in
    main_ [ Attr.id "game", Attr.class "shell game" ]
        [ header [ Attr.class "top" ]
            [ div [ Attr.class "tbox" ]
                [ span
                    [ Attr.id "tm"
                    , Attr.classList [ ( "low", state.timerLow ) ]
                    ]
                    [ text state.timerText ]
                , small [ Attr.id "tx" ]
                    [ text (String.fromInt state.discardX ++ " da scartare") ]
                ]
            , button
                [ Attr.type_ "button"
                , Attr.id "pause"
                , Attr.class "ic"
                , Attr.attribute "aria-label" "Pausa e menu"
                , Events.onClick cfg.onPauseMenu
                ]
                [ text "II" ]
            ]
        , div [ Attr.id "felt", Attr.class "felt" ]
            (List.indexedMap (Seat.viewSeatChip cfg n state.me state.afkLeft) state.seats
                ++ [ Pile.viewMid state ]
                ++ Seat.takeFlyNodes fxChrome n state.me
            )
        , div
            [ Attr.id "claim"
            , Attr.classList [ ( "claim", True ), ( "hot", state.claimHot ) ]
            ]
            [ text state.claim ]
        , ol [ Attr.id "log", Attr.class "log" ]
            (List.map (\line -> li [] [ text line ]) state.log)
        , Pile.viewAct cfg state
        , case state.netNote of
            Just note ->
                p [ Attr.id "net", Attr.class "note" ] [ text note ]

            Nothing ->
                text ""
        , FxView.fxOverlays fxChrome cfg.motionMsg
        , Prompt.viewPrompt cfg state
        , Pause.viewPause cfg state
        ]
