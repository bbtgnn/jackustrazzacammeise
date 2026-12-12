module Page.Table.Felt.Seat exposing (takeFlyNodes, viewSeatChip)

{-| Seat chips and take-fly animation nodes.
-}

import Fx.Timing as Timing
import Html exposing (Html, div, span, text)
import Html.Attributes as Attr
import Html.Events as Events
import Page.Table.Felt.Chrome exposing (Config, SeatChip)
import Ui.Countdown as Countdown
import Ui.FxView as FxView


viewSeatChip : Config msg -> Int -> Int -> Maybe Float -> Int -> SeatChip -> Html msg
viewSeatChip cfg n me afkLeft i seat =
    let
        pos =
            Timing.seatPct n me i
    in
    div
        ([ Attr.classList
            [ ( "seat", True )
            , ( "hum", seat.human )
            , ( "me", seat.isMe )
            , ( "turn", seat.turn )
            , ( "out", not seat.alive )
            , ( "mine", seat.canTap )
            , ( "got", seat.takeHere )
            ]
         , Attr.attribute "data-seat" (String.fromInt i)
         , Attr.style "left" (String.fromFloat pos.x ++ "%")
         , Attr.style "top" (String.fromFloat pos.y ++ "%")
         ]
            ++ (if seat.canTap then
                    [ Events.onClick cfg.onTap ]

                else
                    []
               )
        )
        [ div
            [ Attr.classList
                [ ( "dk", True )
                , ( "none", seat.layers == 0 )
                ]
            ]
            (List.range 0 (seat.layers - 1)
                |> List.map (\k -> Html.node "i" [ Attr.style "--k" (String.fromInt k) ] [])
            )
        , if seat.takeHere then
            span [ Attr.class "fl" ] [ text ("+" ++ String.fromInt seat.takeN) ]

          else
            text ""
        , div [ Attr.class "np" ]
            [ span [ Attr.class "nm" ] [ text seat.name ]
            , span [ Attr.class "ct" ] [ text seat.countLabel ]
            , span [ Attr.class "cdw" ]
                [ if seat.showAfk then
                    Countdown.afkCountdownBar afkLeft

                  else
                    text ""
                ]
            ]
        ]


takeFlyNodes : FxView.FxChrome -> Int -> Int -> List (Html msg)
takeFlyNodes chrome n me =
    case chrome.fxOverlay.take of
        Nothing ->
            []

        Just t ->
            if not (Timing.takeFlyEnabled chrome.reducedMotion) then
                []

            else
                let
                    target =
                        Timing.seatPct n me t.owner

                    flyMs =
                        (Timing.tkMs chrome.settingsTk).fly

                    count =
                        min 8 (max 1 t.n)
                in
                List.range 0 (count - 1)
                    |> List.map
                        (\k ->
                            div
                                [ Attr.class "fly"
                                , Attr.style "--tx" (String.fromFloat target.x ++ "%")
                                , Attr.style "--ty" (String.fromFloat target.y ++ "%")
                                , Attr.style "--fly" (String.fromInt flyMs ++ "ms")
                                , Attr.style "--d"
                                    (String.fromInt
                                        (round (toFloat (count - 1 - k) * toFloat flyMs * 0.1))
                                        ++ "ms"
                                    )
                                , Attr.style "--rot" (String.fromInt (18 + k * 6) ++ "deg")
                                ]
                                [ div [ Attr.class "dk" ]
                                    [ Html.node "i" [ Attr.style "--k" "0" ] [] ]
                                ]
                        )
