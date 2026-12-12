module Screen exposing
    ( Event(..)
    , LobbyModel
    , OverModel
    , PlayBag
    , Screen
    , TableModel
    , TablePlay(..)
    , emptyPlayBag
    , enterGuest
    , enterHost
    , enterLobby
    , enterLocal
    , isGuestPlay
    , isHostPlay
    , isLobby
    , isLocalPlay
    , isOver
    , isSetup
    , isTable
    , lobby
    , local
    , mapLobby
    , mapOver
    , mapSetup
    , mapTable
    , match
    , over
    , play
    , putLocal
    , putMatch
    , putSnapshot
    , quit
    , rematchHost
    , rematchLocal
    , setup
    , setupModel
    , snapshot
    , step
    , syncGuest
    , syncLocal
    , syncMatch
    , table
    , tag
    , toSetup
    )

{-| Outer screen lifecycle via phantom State tags.
Setup ⇄ Lobby → Table → Over → Setup (quit paths from Table/Over).
-}

import Domain.Match as Match
import Local.Fx as Fx
import Online.Connection as Conn exposing (Connection)
import Online.Guest as Guest
import Online.Host as Host
import Online.Protocol as Protocol exposing (Snapshot)
import Page.Lobby as Lobby
import Page.Setup as Setup
import Page.Table.Local as LocalTable
import StateMachine exposing (Allowed, State(..), untag)



-- TYPES


type TablePlay
    = Local LocalTable.Model
    | Host Match.Match
    | Guest Snapshot


type alias PlayBag =
    { mode : Setup.Mode
    , log : List String
    , paused : Bool
    , menuOpen : Bool
    , tLeft : Float
    , scheduleId : Int
    , afkLeft : Maybe Float
    , swapSel : Maybe Int
    , winnerName : Maybe String
    , fxOverlay : Fx.Overlay
    , fxGen : Int
    , slapId : Maybe Int
    , connection : Connection
    , onlineCode : String
    , onlineStatus : String
    , hostRetries : Int
    , host : Host.HostState
    , guest : Guest.GuestState
    , remoteHostId : Maybe String
    , hostGoneArmed : Bool
    , hostGoneCheck : Int
    }


type alias LobbyModel =
    Lobby.Model


type alias TableModel =
    { play : TablePlay
    , bag : PlayBag
    }


type alias OverModel =
    { play : TablePlay
    , bag : PlayBag
    }


type Screen
    = Setup (State { lobby : Allowed, table : Allowed } Setup.Model)
    | Lobby (State { setup : Allowed, table : Allowed } LobbyModel)
    | Table (State { over : Allowed, setup : Allowed, lobby : Allowed } TableModel)
    | Over (State { setup : Allowed, table : Allowed, lobby : Allowed } OverModel)


type Event
    = EnterLobby LobbyModel
    | EnterTable TableModel
    | UpdateTable TableModel
    | UpdateOver OverModel
    | Finish
    | FinishWith TableModel
    | Rematch TableModel
    | QuitTo Setup.Model



-- CONSTRUCT


emptyPlayBag : PlayBag
emptyPlayBag =
    { mode = Setup.Local
    , log = []
    , paused = False
    , menuOpen = False
    , tLeft = 0
    , scheduleId = 0
    , afkLeft = Nothing
    , swapSel = Nothing
    , winnerName = Nothing
    , fxOverlay = Fx.emptyOverlay
    , fxGen = 0
    , slapId = Nothing
    , connection = Conn.idle
    , onlineCode = ""
    , onlineStatus = ""
    , hostRetries = 0
    , host = Host.init
    , guest = Guest.init
    , remoteHostId = Nothing
    , hostGoneArmed = False
    , hostGoneCheck = 0
    }


setup : Setup.Model -> Screen
setup model =
    Setup (State model)


toSetup : Setup.Model -> Screen
toSetup =
    setup



-- STEP


step : Event -> Screen -> Maybe Screen
step event screen =
    case ( screen, event ) of
        ( Setup _, EnterLobby lobby_ ) ->
            Just (Lobby (State lobby_))

        ( Setup _, EnterTable table_ ) ->
            Just (Table (State table_))

        ( Lobby _, EnterTable table_ ) ->
            Just (Table (State table_))

        ( Lobby _, QuitTo setup_ ) ->
            Just (setup setup_)

        ( Table _, UpdateTable table_ ) ->
            Just (Table (State table_))

        ( Table _, EnterLobby lobby_ ) ->
            Just (Lobby (State lobby_))

        ( Over _, UpdateOver over_ ) ->
            Just (Over (State over_))

        ( Over _, EnterLobby lobby_ ) ->
            Just (Lobby (State lobby_))

        ( Table s, Finish ) ->
            let
                t =
                    untag s
            in
            Just (Over (State { play = t.play, bag = t.bag }))

        ( Table _, FinishWith table_ ) ->
            Just (Over (State { play = table_.play, bag = table_.bag }))

        ( Table _, QuitTo setup_ ) ->
            Just (setup setup_)

        ( Over _, QuitTo setup_ ) ->
            Just (setup setup_)

        ( Over _, Rematch table_ ) ->
            Just (Table (State table_))

        _ ->
            Nothing


enterLobby : LobbyModel -> Screen -> Maybe Screen
enterLobby lobby_ =
    step (EnterLobby lobby_)


enterLocal : LocalTable.Model -> PlayBag -> Screen -> Maybe Screen
enterLocal localModel bag =
    step (EnterTable { play = Local localModel, bag = bag })


enterHost : Match.Match -> PlayBag -> Screen -> Maybe Screen
enterHost m bag =
    step (EnterTable { play = Host m, bag = bag })


enterGuest : Snapshot -> PlayBag -> Screen -> Maybe Screen
enterGuest snap bag =
    step (EnterTable { play = Guest snap, bag = bag })


quit : Setup.Model -> Screen -> Maybe Screen
quit setup_ =
    step (QuitTo setup_)


rematchLocal : LocalTable.Model -> PlayBag -> Screen -> Maybe Screen
rematchLocal localModel bag =
    step (Rematch { play = Local localModel, bag = bag })


rematchHost : Match.Match -> PlayBag -> Screen -> Maybe Screen
rematchHost m bag =
    step (Rematch { play = Host m, bag = bag })


{-| Place Local model on Table/Over play; Table→Over when Match is finished.
-}
syncLocal : LocalTable.Model -> Screen -> Maybe Screen
syncLocal localModel screen =
    syncPlay (Local localModel) (Match.isOver localModel.match) screen


{-| Update Local/Host Match; move Table→Over when the Match is finished.
For Local, preserves chrome and only replaces Match inside the page model.
-}
syncMatch : Match.Match -> Screen -> Maybe Screen
syncMatch m screen =
    case play screen of
        Just (Local localModel) ->
            syncPlay (Local { localModel | match = m }) (Match.isOver m) screen

        Just (Host _) ->
            syncPlay (Host m) (Match.isOver m) screen

        _ ->
            Nothing


{-| Place or refresh Guest Snapshot; enter Table from Setup/Lobby; rematch Over→Table.
-}
syncGuest : Snapshot -> PlayBag -> Screen -> Maybe Screen
syncGuest snap bag screen =
    let
        over_ =
            snap.ov || snap.go /= Nothing

        table_ =
            { play = Guest snap, bag = bag }
    in
    case screen of
        Setup _ ->
            enterGuest snap bag screen
                |> Maybe.andThen
                    (\tableScreen ->
                        if over_ then
                            step Finish tableScreen

                        else
                            Just tableScreen
                    )

        Lobby _ ->
            enterGuest snap bag screen
                |> Maybe.andThen
                    (\tableScreen ->
                        if over_ then
                            step Finish tableScreen

                        else
                            Just tableScreen
                    )

        Table _ ->
            syncPlay (Guest snap) over_ screen

        Over _ ->
            if over_ then
                step (UpdateOver table_) screen

            else
                step (Rematch table_) screen


syncPlay : TablePlay -> Bool -> Screen -> Maybe Screen
syncPlay play_ overFlag screen =
    case ( screen, overFlag ) of
        ( Table s, True ) ->
            let
                bag =
                    (untag s).bag
            in
            step (FinishWith { play = play_, bag = bag }) screen

        ( Table s, False ) ->
            let
                bag =
                    (untag s).bag
            in
            step (UpdateTable { play = play_, bag = bag }) screen

        ( Over s, True ) ->
            let
                bag =
                    (untag s).bag
            in
            step (UpdateOver { play = play_, bag = bag }) screen

        ( Over s, False ) ->
            let
                bag =
                    (untag s).bag
            in
            step (Rematch { play = play_, bag = bag }) screen

        _ ->
            Nothing



-- QUERIES


isSetup : Screen -> Bool
isSetup screen =
    case screen of
        Setup _ ->
            True

        _ ->
            False


isLobby : Screen -> Bool
isLobby screen =
    case screen of
        Lobby _ ->
            True

        _ ->
            False


isTable : Screen -> Bool
isTable screen =
    case screen of
        Table _ ->
            True

        _ ->
            False


isOver : Screen -> Bool
isOver screen =
    case screen of
        Over _ ->
            True

        _ ->
            False


setupModel : Screen -> Maybe Setup.Model
setupModel screen =
    case screen of
        Setup s ->
            Just (untag s)

        _ ->
            Nothing


lobby : Screen -> Maybe LobbyModel
lobby screen =
    case screen of
        Lobby s ->
            Just (untag s)

        _ ->
            Nothing


table : Screen -> Maybe TableModel
table screen =
    case screen of
        Table s ->
            Just (untag s)

        _ ->
            Nothing


over : Screen -> Maybe OverModel
over screen =
    case screen of
        Over s ->
            Just (untag s)

        _ ->
            Nothing


play : Screen -> Maybe TablePlay
play screen =
    case screen of
        Table s ->
            Just (untag s).play

        Over s ->
            Just (untag s).play

        _ ->
            Nothing


match : Screen -> Maybe Match.Match
match screen =
    case play screen of
        Just (Local localModel) ->
            Just localModel.match

        Just (Host m) ->
            Just m

        _ ->
            Nothing


local : Screen -> Maybe LocalTable.Model
local screen =
    case play screen of
        Just (Local localModel) ->
            Just localModel

        _ ->
            Nothing


snapshot : Screen -> Maybe Snapshot
snapshot screen =
    case play screen of
        Just (Guest s) ->
            Just s

        _ ->
            Nothing


isLocalPlay : Screen -> Bool
isLocalPlay screen =
    case play screen of
        Just (Local _) ->
            True

        _ ->
            False


isHostPlay : Screen -> Bool
isHostPlay screen =
    case play screen of
        Just (Host _) ->
            True

        _ ->
            False


isGuestPlay : Screen -> Bool
isGuestPlay screen =
    case play screen of
        Just (Guest _) ->
            True

        _ ->
            False


mapSetup : (Setup.Model -> Setup.Model) -> Screen -> Screen
mapSetup f screen =
    case screen of
        Setup s ->
            Setup (State (f (untag s)))

        _ ->
            screen


mapLobby : (LobbyModel -> LobbyModel) -> Screen -> Screen
mapLobby f screen =
    case screen of
        Lobby s ->
            Lobby (State (f (untag s)))

        _ ->
            screen


mapTable : (TableModel -> TableModel) -> Screen -> Screen
mapTable f screen =
    case screen of
        Table s ->
            Table (State (f (untag s)))

        _ ->
            screen


mapOver : (OverModel -> OverModel) -> Screen -> Screen
mapOver f screen =
    case screen of
        Over s ->
            Over (State (f (untag s)))

        _ ->
            screen


{-| Replace entire Local page model on Table/Over; no-op otherwise.
-}
putLocal : LocalTable.Model -> Screen -> Screen
putLocal localModel screen =
    case screen of
        Table s ->
            let
                t =
                    untag s
            in
            case t.play of
                Local _ ->
                    Table (State { t | play = Local localModel })

                _ ->
                    screen

        Over s ->
            let
                t =
                    untag s
            in
            case t.play of
                Local _ ->
                    Over (State { t | play = Local localModel })

                _ ->
                    screen

        _ ->
            screen


{-| Replace Match inside Local/Host Table or Over; no-op otherwise.
Local keeps chrome; only Match is swapped.
-}
putMatch : Match.Match -> Screen -> Screen
putMatch m screen =
    case screen of
        Table s ->
            let
                t =
                    untag s
            in
            case t.play of
                Local localModel ->
                    Table (State { t | play = Local { localModel | match = m } })

                Host _ ->
                    Table (State { t | play = Host m })

                Guest _ ->
                    screen

        Over s ->
            let
                t =
                    untag s
            in
            case t.play of
                Local localModel ->
                    Over (State { t | play = Local { localModel | match = m } })

                Host _ ->
                    Over (State { t | play = Host m })

                Guest _ ->
                    screen

        _ ->
            screen


{-| Replace Snapshot inside Guest Table or Over; no-op otherwise.
-}
putSnapshot : Snapshot -> Screen -> Screen
putSnapshot snap screen =
    case screen of
        Table s ->
            let
                t =
                    untag s
            in
            case t.play of
                Guest _ ->
                    Table (State { t | play = Guest snap })

                _ ->
                    screen

        Over s ->
            let
                t =
                    untag s
            in
            case t.play of
                Guest _ ->
                    Over (State { t | play = Guest snap })

                _ ->
                    screen

        _ ->
            screen


tag : Screen -> String
tag screen =
    case screen of
        Setup _ ->
            "setup"

        Lobby _ ->
            "lobby"

        Table _ ->
            "table"

        Over _ ->
            "over"
