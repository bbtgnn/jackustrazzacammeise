module View.Over exposing
    ( GuestConfig
    , GuestState
    , MatchConfig
    , MatchState
    , viewGuest
    , viewMatch
    )

{-| Local/Host and Guest game-over screens.
-}

import Anim.Engine.Transition as Transition
import Domain.Match as Match
import Html exposing (Html, button, div, h2, li, main_, ol, p, text)
import Html.Attributes as Attr
import Html.Events as Events
import Local.Fx as Fx
import Local.Settings exposing (Speed)
import Page.Setup as Setup
import Page.Table.Shared as Shared


type alias MatchState =
    { winnerName : Maybe String
    , match : Maybe Match.Match
    , isHost : Bool
    , mode : Setup.Mode
    , fxOverlay : Fx.Overlay
    , motion : Transition.AnimState
    , reducedMotion : Bool
    , settingsTk : Speed
    }


type alias MatchConfig msg =
    { rematch : msg
    , quitOrLeave : msg
    , motionMsg : Transition.AnimMsg -> msg
    }


type alias GuestState =
    { winner : String
    , rank : List String
    , st : String
    , fxOverlay : Fx.Overlay
    , motion : Transition.AnimState
    , reducedMotion : Bool
    , settingsTk : Speed
    }


type alias GuestConfig msg =
    { leaveTable : msg
    , motionMsg : Transition.AnimMsg -> msg
    }


viewMatch : MatchConfig msg -> MatchState -> Html msg
viewMatch cfg state =
    let
        w =
            Maybe.withDefault "Nessuno" state.winnerName

        fxChrome =
            { fxOverlay = state.fxOverlay
            , motion = state.motion
            , reducedMotion = state.reducedMotion
            , settingsTk = state.settingsTk
            }
    in
    main_ [ Attr.class "shell" ]
        [ Shared.fxOverlays fxChrome cfg.motionMsg
        , div [ Attr.class "ov" ]
            [ div
                (Attr.class "modal"
                    :: Transition.attributes "modal" state.motion
                    ++ Transition.events cfg.motionMsg
                )
                [ h2 [] [ text "Partita finita" ]
                , p [] [ text ("Vince " ++ w ++ ".") ]
                , ol [ Attr.class "rank" ]
                    (case state.match of
                        Just m ->
                            Match.seats m
                                |> List.sortBy
                                    (\s ->
                                        if s.alive then
                                            -99

                                        else
                                            -s.outOrder
                                    )
                                |> List.map (\s -> li [] [ text s.name ])

                        Nothing ->
                            []
                    )
                , if state.isHost then
                    button [ Attr.type_ "button", Attr.class "big", Attr.id "again", Events.onClick cfg.rematch ] [ text "Ancora una" ]

                  else
                    text ""
                , button
                    [ Attr.type_ "button"
                    , Attr.class "big"
                    , Events.onClick cfg.quitOrLeave
                    ]
                    [ text
                        (case state.mode of
                            Setup.Online ->
                                "Esci dal tavolo"

                            Setup.Local ->
                                "Torna al setup"
                        )
                    ]
                ]
            ]
        ]


viewGuest : GuestConfig msg -> GuestState -> Html msg
viewGuest cfg state =
    let
        fxChrome =
            { fxOverlay = state.fxOverlay
            , motion = state.motion
            , reducedMotion = state.reducedMotion
            , settingsTk = state.settingsTk
            }
    in
    main_ [ Attr.class "shell" ]
        [ Shared.fxOverlays fxChrome cfg.motionMsg
        , div [ Attr.class "ov" ]
            [ div
                (Attr.class "modal"
                    :: Transition.attributes "modal" state.motion
                    ++ Transition.events cfg.motionMsg
                )
                [ h2 [] [ text ("Vince " ++ state.winner ++ "!") ]
                , p [] [ text "Ha stracciato la camicia a tutti." ]
                , ol [ Attr.class "rank" ]
                    (List.map (\n -> li [] [ text n ]) state.rank)
                , if String.isEmpty state.st then
                    text ""

                  else
                    p [ Attr.class "st" ] [ text state.st ]
                , p [ Attr.class "st" ] [ text "Se il banco fa la rivincita, la partita riparte da sola." ]
                , button [ Attr.type_ "button", Attr.class "ghost", Events.onClick cfg.leaveTable ] [ text "Esci dal tavolo" ]
                ]
            ]
        ]
