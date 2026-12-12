module Page.Table.Felt.Pile exposing (viewAct, viewCard, viewMid)

{-| Mid pile, act button, and card faces.
-}

import Html exposing (Html, b, button, div, small, span, text)
import Html.Attributes as Attr
import Html.Events as Events
import Page.Table.Felt.Chrome exposing (CardFace, Config, State)
import Ui.Countdown as Countdown


viewMid : State -> Html msg
viewMid state =
    div [ Attr.class "mid" ]
        [ div [ Attr.id "pile", Attr.class "pile" ]
            (if List.isEmpty state.topCards then
                [ div [ Attr.class "empty" ] [ text "mazzo\nvuoto" ] ]

             else
                List.indexedMap (\i c -> viewCard state.slapId c i) state.topCards
            )
        , div [ Attr.id "cnt", Attr.class "cnt" ]
            [ text
                (String.fromInt state.pileCount
                    ++ (if state.pileCount == 1 then
                            " carta al centro"

                        else
                            " carte al centro"
                       )
                    ++ (if state.burned > 0 then
                            " · " ++ String.fromInt state.burned ++ " bruciate"

                        else
                            ""
                       )
                )
            ]
        ]


viewAct : Config msg -> State -> Html msg
viewAct cfg state =
    button
        [ Attr.type_ "button"
        , Attr.id "act"
        , Attr.class "act"
        , Attr.disabled (not state.actEnabled)
        , Events.onClick cfg.onTap
        ]
        [ span [ Attr.class "back" ] []
        , span [ Attr.class "al" ]
            [ b [ Attr.id "aw" ] [ text state.actTitle ]
            , small [ Attr.id "as" ] [ text state.actSubtitle ]
            ]
        , span [ Attr.id "ac", Attr.class "acn" ] [ text state.actCount ]
        , span [ Attr.id "acb" ]
            [ if state.actShowAfk then
                Countdown.afkCountdownBar state.afkLeft

              else
                text ""
            ]
        ]


viewCard : Maybe Int -> CardFace -> Int -> Html msg
viewCard slapId c i =
    let
        red =
            c.suit == "♥" || c.suit == "♦"

        slap =
            slapId == Just c.id

        cls =
            String.join " "
                [ "card"
                , "slot"
                , if c.rank == "JK" then
                    "jk"

                  else if c.rank == "RG" then
                    "rg"

                  else if red then
                    "red"

                  else
                    ""
                , if c.special then
                    "sp"

                  else
                    ""
                , if slap then
                    "in"

                  else
                    ""
                ]

        label =
            if c.rank == "JK" then
                "JOLLY"

            else if c.rank == "RG" then
                "§"

            else
                c.rank ++ c.suit
    in
    div
        [ Attr.class cls
        , Attr.style "--o" (String.fromInt i)
        , Attr.style "--r" (String.fromInt (modBy 11 (i * 3) - 5) ++ "deg")
        ]
        [ text label ]
