module Copy exposing
    ( afkFraction
    , afkPromptLog
    , afkWaitLog
    , claimBanner
    , formatTimer
    , pushLog
    , seatName
    )

{-| Italian / presentation strings for match chrome + shared log push.
-}

import Domain.Match as Match exposing (Match)
import Domain.Match.Types exposing (Mode(..))


formatTimer : Int -> String
formatTimer totalSec =
    let
        s =
            max 0 totalSec

        m =
            s // 60

        r =
            modBy 60 s
    in
    String.fromInt m
        ++ ":"
        ++ (if r < 10 then
                "0" ++ String.fromInt r

            else
                String.fromInt r
           )


seatName : Match -> Int -> String
seatName m i =
    Match.seats m
        |> List.drop i
        |> List.head
        |> Maybe.map .name
        |> Maybe.withDefault ("#" ++ String.fromInt i)


{-| Oracle wait AFK log: `"Name: 10 secondi finiti, scarto automatico."`
-}
afkWaitLog : String -> String
afkWaitLog name =
    name ++ ": 10 secondi finiti, scarto automatico."


{-| Oracle prompt AFK log: `"Name: 10 secondi finiti, scelta automatica."`
-}
afkPromptLog : String -> String
afkPromptLog name =
    name ++ ": 10 secondi finiti, scelta automatica."


{-| Remaining AFK fraction for countdown bars (`leftMs / totalMs`, clamped).
-}
afkFraction : Float -> Float -> Float
afkFraction leftMs totalMs =
    if totalMs <= 0 then
        0

    else
        clamp 0 1 (leftMs / totalMs)


claimBanner : Match -> String
claimBanner m =
    case Match.mode m of
        Prompting _ ->
            case Match.promptSeat m of
                Just i ->
                    seatName m i ++ " sta scegliendo…"

                Nothing ->
                    "Scelta in corso…"

        Timing ->
            "Scarto del timer: " ++ String.fromInt (Match.discardX m) ++ " carte a testa"

        Jacking ->
            "Jack Rosso: tutti scartano una carta"

        Playing ->
            case Match.pendOwner m of
                Just o ->
                    seatName m o ++ " prende!"

                Nothing ->
                    case Match.claim m of
                        Just c ->
                            claimLine m c

                        Nothing ->
                            if Match.timerExpired m then
                                "Tempo scaduto!"

                            else
                                ""


claimLine : Match -> Match.Claim -> String
claimLine m c =
    let
        nm =
            seatName m c.owner

        tail =
            if c.last then
                " · ultima chance"

            else
                ""
    in
    case c.kind of
        "K" ->
            case c.left of
                Nothing ->
                    "K di " ++ nm ++ ": la prossima carta decide" ++ tail

                Just 1 ->
                    "K di " ++ nm ++ ": manca 1 carta" ++ tail

                Just n ->
                    "K di " ++ nm ++ ": mancano " ++ String.fromInt n ++ " carte" ++ tail

        "A" ->
            "Asso di " ++ nm ++ leftTail c.left ++ tail

        "2" ->
            "Due di " ++ nm ++ leftTail c.left ++ tail

        "3" ->
            "Tre di " ++ nm ++ leftTail c.left ++ tail

        other ->
            other ++ " di " ++ nm ++ leftTail c.left ++ tail


leftTail : Maybe Int -> String
leftTail left =
    case left of
        Just 1 ->
            ": manca 1"

        Just n ->
            ": mancano " ++ String.fromInt n

        Nothing ->
            ""


pushLog : String -> List String -> List String
pushLog line log =
    List.take 30 (line :: log)
