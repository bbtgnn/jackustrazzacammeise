module App exposing
    ( App
    , Event(..)
    , TablePlay(..)
    , enterGuest
    , enterHost
    , enterLocal
    , isGuestPlay
    , isHostPlay
    , isLocalPlay
    , isOver
    , isSetup
    , isTable
    , match
    , play
    , putMatch
    , putSnapshot
    , quit
    , rematchHost
    , rematchLocal
    , setup
    , snapshot
    , step
    , syncGuest
    , syncMatch
    , tag
    )

{-| Outer app lifecycle via phantom State tags.
Setup → Table → Over → Setup (quit paths from Table/Over).
At Table/Over the game payload is always present: Local Match | Host Match | Guest Snapshot.
-}

import Domain.Match as Match
import Online.Protocol as Protocol exposing (Snapshot)
import StateMachine exposing (Allowed, State(..), untag)



-- TYPES


type TablePlay
    = Local Match.Match
    | Host Match.Match
    | Guest Snapshot


type App
    = Setup (State { table : Allowed } {})
    | Table (State { over : Allowed, setup : Allowed } TablePlay)
    | Over (State { setup : Allowed, table : Allowed } TablePlay)


type Event
    = EnterTable TablePlay
    | Update TablePlay
    | Finish
    | FinishWith TablePlay
    | Rematch TablePlay
    | Quit



-- CONSTRUCT


setup : App
setup =
    Setup (State {})



-- STEP


step : Event -> App -> Maybe App
step event app =
    case ( app, event ) of
        ( Setup _, EnterTable play_ ) ->
            Just (Table (State play_))

        ( Table _, Update play_ ) ->
            Just (Table (State play_))

        ( Over _, Update play_ ) ->
            Just (Over (State play_))

        ( Table s, Finish ) ->
            Just (Over (State (untag s)))

        ( Table _, FinishWith play_ ) ->
            Just (Over (State play_))

        ( Table _, Quit ) ->
            Just setup

        ( Over _, Quit ) ->
            Just setup

        ( Over _, Rematch play_ ) ->
            Just (Table (State play_))

        _ ->
            Nothing


enterLocal : Match.Match -> App -> Maybe App
enterLocal m =
    step (EnterTable (Local m))


enterHost : Match.Match -> App -> Maybe App
enterHost m =
    step (EnterTable (Host m))


enterGuest : Snapshot -> App -> Maybe App
enterGuest snap =
    step (EnterTable (Guest snap))


quit : App -> Maybe App
quit =
    step Quit


rematchLocal : Match.Match -> App -> Maybe App
rematchLocal m =
    step (Rematch (Local m))


rematchHost : Match.Match -> App -> Maybe App
rematchHost m =
    step (Rematch (Host m))


{-| Update Local/Host Match; move Table→Over when the Match is finished.
-}
syncMatch : Match.Match -> App -> Maybe App
syncMatch m app =
    case play app of
        Just (Local _) ->
            syncPlay (Local m) (Match.isOver m) app

        Just (Host _) ->
            syncPlay (Host m) (Match.isOver m) app

        _ ->
            Nothing


{-| Place or refresh Guest Snapshot; enter Table from Setup; rematch Over→Table.
-}
syncGuest : Snapshot -> App -> Maybe App
syncGuest snap app =
    let
        over =
            snap.ov || snap.go /= Nothing

        play_ =
            Guest snap
    in
    case app of
        Setup _ ->
            enterGuest snap app
                |> Maybe.andThen
                    (\table ->
                        if over then
                            step Finish table

                        else
                            Just table
                    )

        Table _ ->
            syncPlay play_ over app

        Over _ ->
            if over then
                step (Update play_) app

            else
                step (Rematch play_) app


syncPlay : TablePlay -> Bool -> App -> Maybe App
syncPlay play_ over app =
    case ( app, over ) of
        ( Table _, True ) ->
            step (FinishWith play_) app

        ( Table _, False ) ->
            step (Update play_) app

        ( Over _, True ) ->
            step (Update play_) app

        ( Over _, False ) ->
            step (Rematch play_) app

        _ ->
            Nothing



-- QUERIES


isSetup : App -> Bool
isSetup app =
    case app of
        Setup _ ->
            True

        _ ->
            False


isTable : App -> Bool
isTable app =
    case app of
        Table _ ->
            True

        _ ->
            False


isOver : App -> Bool
isOver app =
    case app of
        Over _ ->
            True

        _ ->
            False


play : App -> Maybe TablePlay
play app =
    case app of
        Table s ->
            Just (untag s)

        Over s ->
            Just (untag s)

        Setup _ ->
            Nothing


match : App -> Maybe Match.Match
match app =
    case play app of
        Just (Local m) ->
            Just m

        Just (Host m) ->
            Just m

        _ ->
            Nothing


snapshot : App -> Maybe Snapshot
snapshot app =
    case play app of
        Just (Guest s) ->
            Just s

        _ ->
            Nothing


isLocalPlay : App -> Bool
isLocalPlay app =
    case play app of
        Just (Local _) ->
            True

        _ ->
            False


isHostPlay : App -> Bool
isHostPlay app =
    case play app of
        Just (Host _) ->
            True

        _ ->
            False


isGuestPlay : App -> Bool
isGuestPlay app =
    case play app of
        Just (Guest _) ->
            True

        _ ->
            False


{-| Replace Match inside Local/Host Table or Over; no-op otherwise.
-}
putMatch : Match.Match -> App -> App
putMatch m app =
    case app of
        Table s ->
            case untag s of
                Local _ ->
                    Table (State (Local m))

                Host _ ->
                    Table (State (Host m))

                Guest _ ->
                    app

        Over s ->
            case untag s of
                Local _ ->
                    Over (State (Local m))

                Host _ ->
                    Over (State (Host m))

                Guest _ ->
                    app

        Setup _ ->
            app


{-| Replace Snapshot inside Guest Table or Over; no-op otherwise.
-}
putSnapshot : Snapshot -> App -> App
putSnapshot snap app =
    case app of
        Table s ->
            case untag s of
                Guest _ ->
                    Table (State (Guest snap))

                _ ->
                    app

        Over s ->
            case untag s of
                Guest _ ->
                    Over (State (Guest snap))

                _ ->
                    app

        Setup _ ->
            app


tag : App -> String
tag app =
    case app of
        Setup _ ->
            "setup"

        Table _ ->
            "table"

        Over _ ->
            "over"
