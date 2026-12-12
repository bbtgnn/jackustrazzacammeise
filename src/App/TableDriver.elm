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
import App.Env exposing (Env)
import App.Screen as Screen exposing (Root)
import Domain.Match as Match
import Fx.Overlay as Overlay exposing (Overlay)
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
    case Screen.host model.screen of
        Just h ->
            h.host.bindings
                |> List.drop i
                |> List.head
                |> Maybe.map .auto
                |> Maybe.withDefault False

        Nothing ->
            model.env.settings.auto


driveLocal : Root -> LocalTable.Msg -> (LocalTable.Msg -> msg) -> ( Root, Cmd msg )
driveLocal model localMsg toMsg =
    if not (Screen.isTable model.screen) then
        ( model, Cmd.none )

    else
        case Screen.local model.screen of
            Just local0 ->
                let
                    ( local1, cmd ) =
                        LocalTable.update localMsg (localConfig model) local0
                in
                applyLocal model (Just local0) local1 cmd toMsg

            Nothing ->
                ( model, Cmd.none )


driveHost : Root -> HostTable.Msg -> (HostTable.Msg -> msg) -> ( Root, Cmd msg )
driveHost model hostMsg toMsg =
    if not (Screen.isTable model.screen) then
        ( model, Cmd.none )

    else
        case Screen.host model.screen of
            Just host0 ->
                let
                    ( host1, cmd ) =
                        HostTable.update hostMsg (hostConfig model) host0
                in
                applyHost model (Just host0) host1 cmd toMsg

            Nothing ->
                ( model, Cmd.none )


driveGuest : Root -> GuestTable.Msg -> (GuestTable.Msg -> msg) -> ( Root, Cmd msg )
driveGuest model guestMsg toMsg =
    if not (Screen.isTable model.screen) then
        ( model, Cmd.none )

    else
        case Screen.guest model.screen of
            Just guest0 ->
                let
                    ( guest1, cmd ) =
                        GuestTable.update guestMsg (guestConfig model) guest0
                in
                applyGuest model (Just guest0) guest1 cmd toMsg

            Nothing ->
                ( model, Cmd.none )


applyLocal : Root -> Maybe LocalTable.Model -> LocalTable.Model -> Cmd LocalTable.Msg -> (LocalTable.Msg -> msg) -> ( Root, Cmd msg )
applyLocal model prev local1 cmd toMsg =
    let
        env =
            bumpMotion model.env
                (Maybe.map .pacing prev)
                (Maybe.map (\m -> m.pacing.match) prev)
                local1.pacing.match
                local1.pacing.fxOverlay
                local1.pacing.menuOpen
                (Match.isOver local1.pacing.match)

        putScreen scr =
            case prev of
                Nothing ->
                    Screen.enterLocal local1 scr |> Maybe.withDefault scr

                Just _ ->
                    Screen.syncLocal local1 scr
                        |> Maybe.withDefault (Screen.putLocal local1 scr)
    in
    ( { model
        | screen = putScreen model.screen
        , env = { env | seed = local1.seed }
      }
    , Cmd.map toMsg cmd
    )


applyHost : Root -> Maybe HostTable.Model -> HostTable.Model -> Cmd HostTable.Msg -> (HostTable.Msg -> msg) -> ( Root, Cmd msg )
applyHost model prev host1 cmd toMsg =
    let
        env =
            bumpMotion model.env
                (Maybe.map .pacing prev)
                (Maybe.map (\m -> m.pacing.match) prev)
                host1.pacing.match
                host1.pacing.fxOverlay
                host1.pacing.menuOpen
                (Match.isOver host1.pacing.match)

        putScreen scr =
            case prev of
                Nothing ->
                    Screen.enterHost host1 scr |> Maybe.withDefault scr

                Just _ ->
                    Screen.syncHost host1 scr
                        |> Maybe.withDefault (Screen.putHost host1 scr)
    in
    ( { model
        | screen = putScreen model.screen
        , env = { env | seed = host1.seed }
      }
    , Cmd.map toMsg cmd
    )


applyGuest : Root -> Maybe GuestTable.Model -> GuestTable.Model -> Cmd GuestTable.Msg -> (GuestTable.Msg -> msg) -> ( Root, Cmd msg )
applyGuest model prev guest1 cmd toMsg =
    let
        over =
            case guest1.guest.snap of
                Just snap ->
                    snap.ov || snap.go /= Nothing

                Nothing ->
                    False

        prevOverlay =
            Maybe.map .fxOverlay prev |> Maybe.withDefault Overlay.emptyOverlay

        overlay =
            guest1.fxOverlay

        motion =
            model.env.motion
                |> (\ms ->
                        if overlay.toast /= Nothing && overlay.toast /= prevOverlay.toast then
                            Motion.bumpToast ms

                        else
                            ms
                   )
                |> (\ms ->
                        if overlay.shout /= Nothing && overlay.shout /= prevOverlay.shout then
                            Motion.bumpShout ms

                        else
                            ms
                   )
                |> (\ms ->
                        let
                            prevOver =
                                case Maybe.andThen (.guest >> .snap) prev of
                                    Just snap ->
                                        snap.ov || snap.go /= Nothing

                                    Nothing ->
                                        False
                        in
                        if over && not prevOver then
                            Motion.bumpModal ms

                        else
                            ms
                   )
                |> (\ms ->
                        let
                            wasOpen =
                                Maybe.map .menuOpen prev |> Maybe.withDefault False
                        in
                        if guest1.menuOpen && not wasOpen then
                            Motion.bumpModal ms

                        else
                            ms
                   )

        env =
            model.env

        putScreen =
            Screen.syncGuest guest1 model.screen
                |> Maybe.withDefault (Screen.putGuest guest1 model.screen)
    in
    ( { model | screen = putScreen, env = { env | motion = motion } }
    , Cmd.map toMsg cmd
    )


bumpMotion :
    Env
    -> Maybe { a | fxOverlay : Overlay, menuOpen : Bool }
    -> Maybe Match.Match
    -> Match.Match
    -> Overlay
    -> Bool
    -> Bool
    -> Env
bumpMotion env prev prevMatch match overlay menuOpen over =
    let
        prevOverlay =
            Maybe.map .fxOverlay prev |> Maybe.withDefault Overlay.emptyOverlay

        prevPrompt =
            Maybe.andThen Match.prompt prevMatch

        promptAppeared =
            prevPrompt == Nothing && Match.prompt match /= Nothing

        -- Edge-trigger only: re-bumping every Clock tick while Match.isOver
        -- (Table msgs still readable via Screen.local/host on Over) restarts the
        -- modal animation from opacity 0 and looks like a frozen Over screen.
        justFinished =
            case prevMatch of
                Just pm ->
                    not (Match.isOver pm) && over

                Nothing ->
                    over

        wasOpen =
            Maybe.map .menuOpen prev |> Maybe.withDefault False

        motion =
            env.motion
                |> (\ms ->
                        if overlay.toast /= Nothing && overlay.toast /= prevOverlay.toast then
                            Motion.bumpToast ms

                        else
                            ms
                   )
                |> (\ms ->
                        if overlay.shout /= Nothing && overlay.shout /= prevOverlay.shout then
                            Motion.bumpShout ms

                        else
                            ms
                   )
                |> (\ms ->
                        if promptAppeared || justFinished then
                            Motion.bumpModal ms

                        else
                            ms
                   )
                |> (\ms ->
                        if menuOpen && not wasOpen then
                            Motion.bumpModal ms

                        else
                            ms
                   )
    in
    { env | motion = motion }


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
            if Screen.isGuestPlay model1.screen && Screen.isTable model1.screen then
                Ports.peerCmd (OnlineGuest.encodeEmitAct (Protocol.Auto auto))

            else
                Cmd.none

        withHost =
            setHostSeatAuto auto model1
    in
    if Screen.isLocalPlay withHost.screen && Screen.isTable withHost.screen && auto then
        case Screen.local withHost.screen of
            Just local0 ->
                let
                    ( local1, cmd ) =
                        LocalTable.update LocalTable.AutoKick (localConfig withHost) local0

                    ( m2, lcmd ) =
                        applyLocal withHost (Just local0) local1 cmd toLocal
                in
                ( m2, Cmd.batch [ save, guestAct, lcmd ] )

            Nothing ->
                ( withHost, Cmd.batch [ save, guestAct ] )

    else if Screen.isHostPlay withHost.screen && Screen.isTable withHost.screen then
        case Screen.host withHost.screen of
            Just h0 ->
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

            Nothing ->
                ( withHost, Cmd.batch [ save, guestAct ] )

    else
        ( withHost, Cmd.batch [ save, guestAct ] )


setHostSeatAuto : Bool -> Root -> Root
setHostSeatAuto on model =
    case Screen.host model.screen of
        Nothing ->
            model

        Just h ->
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
            { model | screen = Screen.putHost { h | host = host1 } model.screen }
