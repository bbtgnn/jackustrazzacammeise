module App.TableDriver exposing
    ( applyGuest
    , applyHost
    , applyLocal
    , driveGuest
    , driveHost
    , driveLocal
    , guestConfig
    , hostConfig
    , localConfig
    , setAuto
    , viewGuest
    , viewHost
    , viewLocal
    )

{-| Sole Root↔Table adapter: drive/view table TEA, apply nested results, setAuto.

`*Config` stay public so HostLink/GuestLink/Route can cross the Table Config seam
without TableDriver wrapping Out modules.

-}

import Anim.Engine.Transition as Transition
import App.Env as Env
import App.Screen as Screen exposing (Root)
import Domain.Match as Match
import Fx.Overlay as Overlay
import Html exposing (Html)
import Online.Connection as Conn
import Online.GuestMirror as OnlineGuest
import Online.Protocol as Protocol
import Page.Table.Guest as GuestTable
import Page.Table.Host as HostTable
import Page.Table.Local as LocalTable
import Ports
import Settings exposing (Speed)
import Ui.Motion as Motion


localConfig : Root -> LocalTable.Config
localConfig model =
    { settings = model.env.settings
    , autoForSeat = \_ -> model.env.settings.auto
    }


hostConfig : Root -> HostTable.Config
hostConfig model =
    { settings = model.env.settings
    , autoForSeat = \i -> seatIsAuto model i
    }


guestConfig : Root -> GuestTable.Config
guestConfig model =
    { settings = model.env.settings
    , me =
        Screen.presence model.screen
            |> Maybe.andThen (\p -> Conn.me p.connection)
    }


seatIsAuto : Root -> Int -> Bool
seatIsAuto model i =
    case Screen.query model.screen of
        Screen.AtTable (Screen.Host h) ->
            h.host.bindings
                |> List.drop i
                |> List.head
                |> Maybe.map .auto
                |> Maybe.withDefault False

        _ ->
            model.env.settings.auto


driveLocal : Root -> LocalTable.Msg -> (LocalTable.Msg -> msg) -> ( Root, Cmd msg )
driveLocal model localMsg toMsg =
    case Screen.query model.screen of
        Screen.AtTable (Screen.Local local0) ->
            let
                ( local1, cmd ) =
                    LocalTable.update localMsg (localConfig model) local0
            in
            applyLocal model (Just local0) local1 cmd toMsg

        _ ->
            ( model, Cmd.none )


driveHost : Root -> HostTable.Msg -> (HostTable.Msg -> msg) -> ( Root, Cmd msg )
driveHost model hostMsg toMsg =
    case Screen.query model.screen of
        Screen.AtTable (Screen.Host host0) ->
            let
                ( host1, cmd ) =
                    HostTable.update hostMsg (hostConfig model) host0
            in
            applyHost model (Just host0) host1 cmd toMsg

        _ ->
            ( model, Cmd.none )


driveGuest : Root -> GuestTable.Msg -> (GuestTable.Msg -> msg) -> ( Root, Cmd msg )
driveGuest model guestMsg toMsg =
    case Screen.query model.screen of
        Screen.AtTable (Screen.Guest guest0) ->
            let
                ( guest1, cmd ) =
                    GuestTable.update guestMsg (guestConfig model) guest0
            in
            applyGuest model (Just guest0) guest1 cmd toMsg

        _ ->
            ( model, Cmd.none )


applyLocal : Root -> Maybe LocalTable.Model -> LocalTable.Model -> Cmd LocalTable.Msg -> (LocalTable.Msg -> msg) -> ( Root, Cmd msg )
applyLocal model prev local1 cmd toMsg =
    let
        env =
            Env.bumpFrames
                (pacingFrame prev)
                (matchFrame local1.pacing)
                model.env
    in
    ( { model
        | screen = Screen.withTable (Screen.Local local1) model.screen
        , env = { env | seed = local1.seed }
      }
    , Cmd.map toMsg cmd
    )


applyHost : Root -> Maybe HostTable.Model -> HostTable.Model -> Cmd HostTable.Msg -> (HostTable.Msg -> msg) -> ( Root, Cmd msg )
applyHost model prev host1 cmd toMsg =
    let
        env =
            Env.bumpFrames
                (pacingFrame prev)
                (matchFrame host1.pacing)
                model.env
    in
    ( { model
        | screen = Screen.withTable (Screen.Host host1) model.screen
        , env = { env | seed = host1.seed }
      }
    , Cmd.map toMsg cmd
    )


applyGuest : Root -> Maybe GuestTable.Model -> GuestTable.Model -> Cmd GuestTable.Msg -> (GuestTable.Msg -> msg) -> ( Root, Cmd msg )
applyGuest model prev guest1 cmd toMsg =
    let
        env =
            Env.bumpFrames
                (guestFrame prev)
                (guestFrame (Just guest1))
                model.env
    in
    ( { model
        | screen = Screen.withTable (Screen.Guest guest1) model.screen
        , env = env
      }
    , Cmd.map toMsg cmd
    )


emptyFrame : Motion.Frame
emptyFrame =
    { overlay = Overlay.emptyOverlay
    , menuOpen = False
    , prompting = False
    , finished = False
    }


pacingFrame : Maybe { a | pacing : { b | match : Match.Match, fxOverlay : Overlay.Overlay, menuOpen : Bool } } -> Motion.Frame
pacingFrame prev =
    case prev of
        Just m ->
            matchFrame m.pacing

        Nothing ->
            emptyFrame


matchFrame : { a | match : Match.Match, fxOverlay : Overlay.Overlay, menuOpen : Bool } -> Motion.Frame
matchFrame p =
    { overlay = p.fxOverlay
    , menuOpen = p.menuOpen
    , prompting = Match.prompt p.match /= Nothing
    , finished = Match.isOver p.match
    }


guestFrame : Maybe GuestTable.Model -> Motion.Frame
guestFrame maybeGuest =
    case maybeGuest of
        Just g ->
            { overlay = g.chrome.fxOverlay
            , menuOpen = g.chrome.menuOpen
            , prompting = False
            , finished =
                case g.guest.snap of
                    Just snap ->
                        snap.ov || snap.go /= Nothing

                    Nothing ->
                        False
            }

        Nothing ->
            emptyFrame


viewLocal :
    Root
    -> (LocalTable.Msg -> msg)
    -> (Speed -> msg)
    -> (Bool -> msg)
    -> msg
    -> (Transition.AnimMsg -> msg)
    -> LocalTable.Model
    -> Html msg
viewLocal model toMsg setSpeed setAutoMsg quitToSetup motionMsg localModel =
    LocalTable.view
        { toMsg = toMsg
        , setSpeed = setSpeed
        , setAuto = setAutoMsg
        , quitToSetup = quitToSetup
        , motionMsg = motionMsg
        , settings = model.env.settings
        , motion = model.env.motion
        , reducedMotion = model.env.reducedMotion
        , autoForSeat = \i -> seatIsAuto model i
        }
        localModel


viewHost :
    Root
    -> (HostTable.Msg -> msg)
    -> (Speed -> msg)
    -> (Bool -> msg)
    -> msg
    -> (Transition.AnimMsg -> msg)
    -> HostTable.Model
    -> Html msg
viewHost model toMsg setSpeed setAutoMsg leaveTable motionMsg hostModel =
    HostTable.view
        { toMsg = toMsg
        , setSpeed = setSpeed
        , setAuto = setAutoMsg
        , leaveTable = leaveTable
        , motionMsg = motionMsg
        , settings = model.env.settings
        , motion = model.env.motion
        , reducedMotion = model.env.reducedMotion
        , autoForSeat = \i -> seatIsAuto model i
        }
        hostModel


viewGuest :
    Root
    -> (GuestTable.Msg -> msg)
    -> (Bool -> msg)
    -> msg
    -> msg
    -> (Transition.AnimMsg -> msg)
    -> GuestTable.Model
    -> Html msg
viewGuest model toMsg setAutoMsg leaveTable guestRequestPause motionMsg guestModel =
    GuestTable.view
        { toMsg = toMsg
        , setAuto = setAutoMsg
        , leaveTable = leaveTable
        , guestRequestPause = guestRequestPause
        , motionMsg = motionMsg
        , settings = model.env.settings
        , motion = model.env.motion
        , reducedMotion = model.env.reducedMotion
        }
        guestModel


setAuto :
    Bool
    -> Root
    -> (LocalTable.Msg -> msg)
    -> (HostTable.Msg -> msg)
    -> ( Root, Cmd msg )
setAuto auto model toLocal toHost =
    let
        env =
            model.env

        model1 =
            { model
                | env =
                    { env
                        | settings =
                            let
                                s =
                                    env.settings
                            in
                            { s | auto = auto }
                    }
            }

        save =
            Ports.settingsSave (Settings.encode model1.env.settings)

        guestAct =
            case Screen.query model1.screen of
                Screen.AtTable (Screen.Guest _) ->
                    Ports.peerCmd (OnlineGuest.encodeEmitAct (Protocol.Auto auto))

                _ ->
                    Cmd.none

        withHost =
            setHostSeatAuto auto model1
    in
    case Screen.query withHost.screen of
        Screen.AtTable (Screen.Local local0) ->
            if auto then
                let
                    ( local1, cmd ) =
                        LocalTable.update LocalTable.AutoKick (localConfig withHost) local0

                    ( m2, lcmd ) =
                        applyLocal withHost (Just local0) local1 cmd toLocal
                in
                ( m2, Cmd.batch [ save, guestAct, lcmd ] )

            else
                ( withHost, Cmd.batch [ save, guestAct ] )

        Screen.AtTable (Screen.Host h0) ->
            if auto then
                case HostTable.step HostTable.AutoKick (hostConfig withHost) h0 of
                    ( _, [] ) ->
                        let
                            ( h1, bcmd ) =
                                HostTable.effectsToCmd (hostConfig withHost) h0 [ HostTable.Broadcast ]

                            ( m2, acmd ) =
                                applyHost withHost (Just h0) h1 bcmd toHost
                        in
                        ( m2, Cmd.batch [ save, guestAct, acmd ] )

                    ( h1, effects ) ->
                        let
                            ( h2, ecmd ) =
                                HostTable.effectsToCmd (hostConfig withHost) h1 effects

                            ( m2, acmd ) =
                                applyHost withHost (Just h0) h2 ecmd toHost
                        in
                        ( m2, Cmd.batch [ save, guestAct, acmd ] )

            else
                let
                    ( h1, bcmd ) =
                        HostTable.effectsToCmd (hostConfig withHost) h0 [ HostTable.Broadcast ]

                    ( m2, acmd ) =
                        applyHost withHost (Just h0) h1 bcmd toHost
                in
                ( m2, Cmd.batch [ save, guestAct, acmd ] )

        _ ->
            ( withHost, Cmd.batch [ save, guestAct ] )


setHostSeatAuto : Bool -> Root -> Root
setHostSeatAuto on model =
    case Screen.query model.screen of
        Screen.AtTable (Screen.Host h) ->
            let
                me =
                    Conn.peers h.presence.connection
                        |> List.filter .sameTab
                        |> List.head
                        |> Maybe.map .peer

                bindings1 =
                    List.map
                        (\b ->
                            case me of
                                Just pid ->
                                    if b.peer == Just pid then
                                        { b | auto = on }

                                    else
                                        b

                                Nothing ->
                                    b
                        )
                        h.host.bindings

                host1 =
                    let
                        hs =
                            h.host
                    in
                    { hs | bindings = bindings1 }
            in
            { model | screen = Screen.withTable (Screen.Host { h | host = host1 }) model.screen }

        _ ->
            model
