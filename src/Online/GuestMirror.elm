module Online.GuestMirror exposing
    ( ApplyResult(..)
    , GuestState
    , StMsg
    , applySt
    , decodeStMsg
    , encodeEmitAct
    , init
    , mine
    , mySeat
    , tickDisplayTl
    )

{-| Guest mirror of Host Snapshots: apply `st` with oracle onSt seq/e dedupe;
emit `act` only; `tl` display-only.
-}

import Json.Decode as Decode exposing (Decoder)
import Json.Encode as Encode
import Online.Protocol as Protocol exposing (Action, Snapshot)



-- STATE


type alias GuestState =
    { ep : String
    , seq : Int
    , snap : Maybe Snapshot
    , displayTl : Float
    }


type ApplyResult
    = Accepted GuestState
    | Closed
    | Ignored
    | Invalid


type alias StMsg =
    { peer : String
    , snap : Snapshot
    }


init : GuestState
init =
    { ep = ""
    , seq = 0
    , snap = Nothing
    , displayTl = 0
    }



-- APPLY (oracle onSt)


applySt : Snapshot -> GuestState -> ApplyResult
applySt snap state =
    if snap.closed then
        Closed

    else
        let
            plLen =
                List.length snap.pl
        in
        if plLen < 1 || plLen > 10 then
            Invalid

        else if state.ep == snap.e && snap.s <= state.seq then
            Ignored

        else
            Accepted
                { ep = snap.e
                , seq = snap.s
                , snap = Just snap
                , displayTl = snap.tl
                }



-- SEAT HELPERS


mine : String -> Int -> Snapshot -> Bool
mine meIdx i snap =
    case List.drop i snap.pl |> List.head of
        Nothing ->
            False

        Just p ->
            not p.cpu && p.pe == Just meIdx


mySeat : String -> Snapshot -> Maybe Int
mySeat me snap =
    snap.pl
        |> List.indexedMap Tuple.pair
        |> List.filter (\( _, p ) -> not p.cpu && p.pe == Just me)
        |> List.head
        |> Maybe.map Tuple.first



-- DISPLAY-ONLY CLOCK


tickDisplayTl : Float -> GuestState -> GuestState
tickDisplayTl dtSec state =
    case state.snap of
        Nothing ->
            state

        Just snap ->
            if snap.ov || snap.pa || snap.md || snap.te || snap.ph == "timer" then
                state

            else
                { state | displayTl = max 0 (state.displayTl - dtSec) }



-- PORT JSON


encodeEmitAct : Action -> Encode.Value
encodeEmitAct act =
    Encode.object
        [ ( "op", Encode.string "emit" )
        , ( "topic", Encode.string "act" )
        , ( "data", Protocol.encodeAction act )
        ]


decodeStMsg : Decoder StMsg
decodeStMsg =
    Decode.map2 StMsg
        (Decode.field "peer" Decode.string)
        (Decode.field "data" Protocol.decodeSnapshot)
