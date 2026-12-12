module App.TableDriver exposing
    ( Msg(..)
    , ViewWire
    , apply
    , drive
    , guestConfig
    , hostConfig
    , setAuto
    , view
    )

{-| Sole Root↔Table adapter: one TablePlay-shaped drive/apply/view + setAuto.

`hostConfig` / `guestConfig` stay public so HostLink/GuestLink/Route can cross the
Table Config seam; local Config is private (page Intents own Local begin).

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


type Msg
    = Local LocalTable.Msg
    | Host HostTable.Msg
    | Guest GuestTable.Msg


type alias ViewWire msg =
    { toMsg : Msg -> msg
    , setSpeed : Speed -> msg
    , setAuto : Bool -> msg
    , quitToSetup : msg
    , leaveTable : msg
    , guestRequestPause : msg
    , motionMsg : Transition.AnimMsg -> msg
    }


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


drive : Root -> Msg -> (Msg -> msg) -> ( Root, Cmd msg )
drive model msg toMsg =
    case ( Screen.query model.screen, msg ) of
        ( Screen.AtTable (Screen.Local local0), Local localMsg ) ->
            let
                ( local1, cmd ) =
                    LocalTable.update localMsg (localConfig model) local0
            in
            apply model (Just (Screen.Local local0)) (Screen.Local local1) (Cmd.map (toMsg << Local) cmd)

        ( Screen.AtTable (Screen.Host host0), Host hostMsg ) ->
            let
                ( host1, cmd ) =
                    HostTable.update hostMsg (hostConfig model) host0
            in
            apply model (Just (Screen.Host host0)) (Screen.Host host1) (Cmd.map (toMsg << Host) cmd)

        ( Screen.AtTable (Screen.Guest guest0), Guest guestMsg ) ->
            let
                ( guest1, cmd ) =
                    GuestTable.update guestMsg (guestConfig model) guest0
            in
            apply model (Just (Screen.Guest guest0)) (Screen.Guest guest1) (Cmd.map (toMsg << Guest) cmd)

        _ ->
            ( model, Cmd.none )


apply : Root -> Maybe Screen.TablePlay -> Screen.TablePlay -> Cmd msg -> ( Root, Cmd msg )
apply model prev play cmd =
    let
        env =
            Env.bumpFrames (playFrame prev) (playFrame (Just play)) model.env

        env1 =
            case play of
                Screen.Local local1 ->
                    { env | seed = local1.seed }

                Screen.Host host1 ->
                    { env | seed = host1.seed }

                Screen.Guest _ ->
                    env
    in
    ( { model
        | screen = Screen.withTable play model.screen
        , env = env1
      }
    , cmd
    )


emptyFrame : Motion.Frame
emptyFrame =
    { overlay = Overlay.emptyOverlay
    , menuOpen = False
    , prompting = False
    , finished = False
    }


playFrame : Maybe Screen.TablePlay -> Motion.Frame
playFrame maybePlay =
    case maybePlay of
        Just (Screen.Local local) ->
            matchFrame local.pacing

        Just (Screen.Host host) ->
            matchFrame host.pacing

        Just (Screen.Guest g) ->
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


matchFrame : { a | match : Match.Match, fxOverlay : Overlay.Overlay, menuOpen : Bool } -> Motion.Frame
matchFrame p =
    { overlay = p.fxOverlay
    , menuOpen = p.menuOpen
    , prompting = Match.prompt p.match /= Nothing
    , finished = Match.isOver p.match
    }


view : Root -> ViewWire msg -> Screen.TablePlay -> Html msg
view model wire play =
    case play of
        Screen.Local localModel ->
            LocalTable.view
                { toMsg = wire.toMsg << Local
                , setSpeed = wire.setSpeed
                , setAuto = wire.setAuto
                , quitToSetup = wire.quitToSetup
                , motionMsg = wire.motionMsg
                , settings = model.env.settings
                , motion = model.env.motion
                , reducedMotion = model.env.reducedMotion
                , autoForSeat = \i -> seatIsAuto model i
                }
                localModel

        Screen.Host hostModel ->
            HostTable.view
                { toMsg = wire.toMsg << Host
                , setSpeed = wire.setSpeed
                , setAuto = wire.setAuto
                , leaveTable = wire.leaveTable
                , motionMsg = wire.motionMsg
                , settings = model.env.settings
                , motion = model.env.motion
                , reducedMotion = model.env.reducedMotion
                , autoForSeat = \i -> seatIsAuto model i
                }
                hostModel

        Screen.Guest guestModel ->
            GuestTable.view
                { toMsg = wire.toMsg << Guest
                , setAuto = wire.setAuto
                , leaveTable = wire.leaveTable
                , guestRequestPause = wire.guestRequestPause
                , motionMsg = wire.motionMsg
                , settings = model.env.settings
                , motion = model.env.motion
                , reducedMotion = model.env.reducedMotion
                }
                guestModel


setAuto : Bool -> Root -> (Msg -> msg) -> ( Root, Cmd msg )
setAuto auto model toMsg =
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
    in
    case Screen.query model1.screen of
        Screen.AtTable (Screen.Local _) ->
            if auto then
                let
                    ( m2, lcmd ) =
                        drive model1 (Local LocalTable.AutoKick) toMsg
                in
                ( m2, Cmd.batch [ save, guestAct, lcmd ] )

            else
                ( model1, Cmd.batch [ save, guestAct ] )

        Screen.AtTable (Screen.Host _) ->
            let
                ( m2, hcmd ) =
                    drive model1 (Host (HostTable.SetMyAuto auto)) toMsg
            in
            ( m2, Cmd.batch [ save, guestAct, hcmd ] )

        _ ->
            ( model1, Cmd.batch [ save, guestAct ] )
