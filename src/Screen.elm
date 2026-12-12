module Screen exposing
    ( Event(..)
    , LobbyModel
    , OverModel
    , Screen
    , TableModel
    , TablePlay(..)
    , enterGuest
    , enterHost
    , enterLobby
    , enterLocal
    , guest
    , host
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
    , putGuest
    , putHost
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
    , syncHost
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
import Online.Protocol exposing (Snapshot)
import Page.Lobby as Lobby
import Page.Over as Over
import Page.Setup as Setup
import Page.Table.Guest as GuestTable
import Page.Table.Host as HostTable
import Page.Table.Local as LocalTable
import StateMachine exposing (Allowed, State(..), untag)



-- TYPES


type TablePlay
    = Local LocalTable.Model
    | Host HostTable.Model
    | Guest GuestTable.Model


type alias LobbyModel =
    Lobby.Model


type alias TableModel =
    TablePlay


type alias OverModel =
    Over.Model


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
            Just (Over (State (overFromPlay (untag s))))

        ( Table _, FinishWith table_ ) ->
            Just (Over (State (overFromPlay table_)))

        ( Table _, QuitTo setup_ ) ->
            Just (setup setup_)

        ( Over _, QuitTo setup_ ) ->
            Just (setup setup_)

        ( Over _, Rematch table_ ) ->
            Just (Table (State table_))

        _ ->
            Nothing


overFromPlay : TablePlay -> Over.Model
overFromPlay play_ =
    case play_ of
        Local localModel ->
            Over.fromLocal localModel

        Host hostModel ->
            Over.fromHost hostModel

        Guest guestModel ->
            Over.fromGuest guestModel


enterLobby : LobbyModel -> Screen -> Maybe Screen
enterLobby lobby_ =
    step (EnterLobby lobby_)


enterLocal : LocalTable.Model -> Screen -> Maybe Screen
enterLocal localModel =
    step (EnterTable (Local localModel))


enterHost : HostTable.Model -> Screen -> Maybe Screen
enterHost hostModel =
    step (EnterTable (Host hostModel))


enterGuest : GuestTable.Model -> Screen -> Maybe Screen
enterGuest guestModel =
    step (EnterTable (Guest guestModel))


quit : Setup.Model -> Screen -> Maybe Screen
quit setup_ =
    step (QuitTo setup_)


rematchLocal : LocalTable.Model -> Screen -> Maybe Screen
rematchLocal localModel =
    step (Rematch (Local localModel))


rematchHost : HostTable.Model -> Screen -> Maybe Screen
rematchHost hostModel =
    step (Rematch (Host hostModel))


{-| Place Local model on Table/Over play; Table→Over when Match is finished.
-}
syncLocal : LocalTable.Model -> Screen -> Maybe Screen
syncLocal localModel screen =
    syncPlay (Local localModel) (Match.isOver localModel.match) screen


{-| Place Host model on Table/Over; Table→Over when Match is finished.
-}
syncHost : HostTable.Model -> Screen -> Maybe Screen
syncHost hostModel screen =
    syncPlay (Host hostModel) (Match.isOver hostModel.match) screen


{-| Update Local/Host Match; move Table→Over when the Match is finished.
-}
syncMatch : Match.Match -> Screen -> Maybe Screen
syncMatch m screen =
    case play screen of
        Just (Local localModel) ->
            syncPlay (Local { localModel | match = m }) (Match.isOver m) screen

        Just (Host hostModel) ->
            syncPlay (Host { hostModel | match = m }) (Match.isOver m) screen

        _ ->
            Nothing


{-| Place or refresh Guest page; enter Table from Setup/Lobby; rematch Over→Table.
-}
syncGuest : GuestTable.Model -> Screen -> Maybe Screen
syncGuest guestModel screen =
    let
        over_ =
            case guestModel.guest.snap of
                Just snap ->
                    snap.ov || snap.go /= Nothing

                Nothing ->
                    False
    in
    case screen of
        Setup _ ->
            enterGuest guestModel screen
                |> Maybe.andThen
                    (\tableScreen ->
                        if over_ then
                            step Finish tableScreen

                        else
                            Just tableScreen
                    )

        Lobby _ ->
            enterGuest guestModel screen
                |> Maybe.andThen
                    (\tableScreen ->
                        if over_ then
                            step Finish tableScreen

                        else
                            Just tableScreen
                    )

        Table _ ->
            syncPlay (Guest guestModel) over_ screen

        Over _ ->
            if over_ then
                step (UpdateOver (Over.fromGuest guestModel)) screen

            else
                step (Rematch (Guest guestModel)) screen


syncPlay : TablePlay -> Bool -> Screen -> Maybe Screen
syncPlay play_ overFlag screen =
    case ( screen, overFlag ) of
        ( Table _, True ) ->
            step (FinishWith play_) screen

        ( Table _, False ) ->
            step (UpdateTable play_) screen

        ( Over _, True ) ->
            step (UpdateOver (overFromPlay play_)) screen

        ( Over _, False ) ->
            step (Rematch play_) screen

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


{-| Table play payload only — Over holds a Result projection, not Table models.
-}
play : Screen -> Maybe TablePlay
play screen =
    case screen of
        Table s ->
            Just (untag s)

        _ ->
            Nothing


match : Screen -> Maybe Match.Match
match screen =
    case play screen of
        Just (Local localModel) ->
            Just localModel.match

        Just (Host hostModel) ->
            Just hostModel.match

        Just (Guest _) ->
            Nothing

        Nothing ->
            case over screen of
                Just (Over.Local result) ->
                    Just result.match

                Just (Over.Host result) ->
                    Just result.match

                _ ->
                    Nothing


local : Screen -> Maybe LocalTable.Model
local screen =
    case play screen of
        Just (Local localModel) ->
            Just localModel

        _ ->
            Nothing


host : Screen -> Maybe HostTable.Model
host screen =
    case play screen of
        Just (Host hostModel) ->
            Just hostModel

        _ ->
            Nothing


guest : Screen -> Maybe GuestTable.Model
guest screen =
    case play screen of
        Just (Guest guestModel) ->
            Just guestModel

        _ ->
            Nothing


snapshot : Screen -> Maybe Snapshot
snapshot screen =
    case play screen of
        Just (Guest guestModel) ->
            guestModel.guest.snap

        Nothing ->
            case over screen of
                Just (Over.Guest result) ->
                    result.snap

                _ ->
                    Nothing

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
    putPlay (Local localModel) screen


putHost : HostTable.Model -> Screen -> Screen
putHost hostModel screen =
    putPlay (Host hostModel) screen


putGuest : GuestTable.Model -> Screen -> Screen
putGuest guestModel screen =
    putPlay (Guest guestModel) screen


putPlay : TablePlay -> Screen -> Screen
putPlay play_ screen =
    case screen of
        Table s ->
            case ( untag s, play_ ) of
                ( Local _, Local _ ) ->
                    Table (State play_)

                ( Host _, Host _ ) ->
                    Table (State play_)

                ( Guest _, Guest _ ) ->
                    Table (State play_)

                _ ->
                    screen

        Over s ->
            case ( untag s, play_ ) of
                ( Over.Local _, Local localModel ) ->
                    Over (State (Over.fromLocal localModel))

                ( Over.Host _, Host hostModel ) ->
                    Over (State (Over.fromHost hostModel))

                ( Over.Guest _, Guest guestModel ) ->
                    Over (State (Over.fromGuest guestModel))

                _ ->
                    screen

        _ ->
            screen


{-| Replace Match inside Local/Host Table or Over Result; no-op otherwise.
-}
putMatch : Match.Match -> Screen -> Screen
putMatch m screen =
    case play screen of
        Just (Local localModel) ->
            putLocal { localModel | match = m } screen

        Just (Host hostModel) ->
            putHost { hostModel | match = m } screen

        Just (Guest _) ->
            screen

        Nothing ->
            case over screen of
                Just (Over.Local result) ->
                    mapOver (\_ -> Over.Local { result | match = m }) screen

                Just (Over.Host result) ->
                    mapOver (\_ -> Over.Host { result | match = m }) screen

                _ ->
                    screen


{-| Replace Snapshot inside Guest Table or Over Result; no-op otherwise.
-}
putSnapshot : Snapshot -> Screen -> Screen
putSnapshot snap screen =
    case guest screen of
        Just guestModel ->
            putGuest
                { guestModel
                    | guest =
                        let
                            g =
                                guestModel.guest
                        in
                        { g | snap = Just snap }
                }
                screen

        Nothing ->
            case over screen of
                Just (Over.Guest result) ->
                    mapOver (\_ -> Over.Guest { result | snap = Just snap }) screen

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
