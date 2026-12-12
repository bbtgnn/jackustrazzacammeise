module App.Screen exposing
    ( Event(..)
    , LobbyModel
    , OverModel
    , Query(..)
    , Root
    , Screen
    , TableModel
    , TablePlay(..)
    , currentGuest
    , mapLobby
    , mapOver
    , match
    , presence
    , query
    , setup
    , snapshot
    , step
    , withTable
    )

{-| Outer screen lifecycle via phantom State tags.
Setup ⇄ Lobby → Table → Over → Setup (quit paths from Table/Over).

External seam: `query` (inspect), `step`/`Event` (transition), `withTable` (place play).

-}

import App.Env exposing (Env)
import Domain.Match as Match
import Online.Presence exposing (Presence)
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


type alias Root =
    { env : Env
    , screen : Screen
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


{-| Phase + payload for view/subs/handlers — one case replaces is\* + getters.
-}
type Query
    = AtSetup Setup.Model
    | AtLobby LobbyModel
    | AtTable TablePlay
    | AtOver OverModel



-- CONSTRUCT


setup : Setup.Model -> Screen
setup model =
    Setup (State model)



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


{-| Place table play: sync (Table/Over + finish/rematch), else enter, else put.
-}
withTable : TablePlay -> Screen -> Screen
withTable play_ screen =
    case syncPlay_ play_ screen of
        Just next ->
            next

        Nothing ->
            case step (EnterTable play_) screen of
                Just next ->
                    next

                Nothing ->
                    putPlay play_ screen


{-| Place or refresh Guest; enter from Setup/Lobby; rematch Over→Table.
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
            step (EnterTable (Guest guestModel)) screen
                |> Maybe.andThen
                    (\tableScreen ->
                        if over_ then
                            step Finish tableScreen

                        else
                            Just tableScreen
                    )

        Lobby _ ->
            step (EnterTable (Guest guestModel)) screen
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


syncPlay_ : TablePlay -> Screen -> Maybe Screen
syncPlay_ play_ screen =
    case play_ of
        Local localModel ->
            syncPlay (Local localModel) (Match.isOver localModel.pacing.match) screen

        Host hostModel ->
            syncPlay (Host hostModel) (Match.isOver hostModel.pacing.match) screen

        Guest guestModel ->
            syncGuest guestModel screen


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


query : Screen -> Query
query screen =
    case screen of
        Setup s ->
            AtSetup (untag s)

        Lobby s ->
            AtLobby (untag s)

        Table s ->
            AtTable (untag s)

        Over s ->
            AtOver (untag s)


match : Screen -> Maybe Match.Match
match screen =
    case query screen of
        AtTable (Local localModel) ->
            Just localModel.pacing.match

        AtTable (Host hostModel) ->
            Just hostModel.pacing.match

        AtOver (Over.Local result) ->
            Just result.match

        AtOver (Over.Host result) ->
            Just result.match

        _ ->
            Nothing


snapshot : Screen -> Maybe Snapshot
snapshot screen =
    case query screen of
        AtTable (Guest guestModel) ->
            guestModel.guest.snap

        AtOver (Over.Guest result) ->
            result.snap

        _ ->
            Nothing


presence : Screen -> Maybe Presence
presence screen =
    case query screen of
        AtLobby lobbyModel ->
            Just lobbyModel.presence

        AtTable (Host hostModel) ->
            Just hostModel.presence

        AtTable (Guest guestModel) ->
            Just guestModel.presence

        AtOver (Over.Host hostResult) ->
            Just hostResult.rematch.presence

        AtOver (Over.Guest guestResult) ->
            Just guestResult.presence

        _ ->
            Nothing


currentGuest : Screen -> Maybe GuestTable.Model
currentGuest screen =
    case query screen of
        AtTable (Guest guestModel) ->
            Just guestModel

        AtOver (Over.Guest guestResult) ->
            Just (Over.hydrateGuest guestResult)

        _ ->
            Nothing


mapLobby : (LobbyModel -> LobbyModel) -> Screen -> Screen
mapLobby f screen =
    case screen of
        Lobby s ->
            Lobby (State (f (untag s)))

        _ ->
            screen


mapOver : (OverModel -> OverModel) -> Screen -> Screen
mapOver f screen =
    case screen of
        Over s ->
            Over (State (f (untag s)))

        _ ->
            screen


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
