module Page.Over exposing
    ( Model(..)
    , Msg(..)
    , Out(..)
    , ViewConfig
    , fromGuest
    , fromHost
    , fromLocal
    , guestOf
    , hostOf
    , localOf
    , mapGuest
    , mapHost
    , mapLocal
    , matchOf
    , snapshotOf
    , subscriptions
    , update
    , view
    )

{-| Result screen for Local / Host / Guest. Owns rematch / quit / leave intents.
-}

import Anim.Engine.Transition as Transition
import Domain.Match as Match
import Html exposing (Html, button, div, h2, li, main_, ol, p, text)
import Html.Attributes as Attr
import Html.Events as Events
import Local.Fx as Fx
import Local.Settings exposing (Speed)
import Online.Protocol exposing (Snapshot)
import Page.Setup as Setup
import Page.Table.Guest as GuestTable
import Page.Table.Host as HostTable
import Page.Table.Local as LocalTable
import Page.Table.Shared as Shared



-- MODEL


type Model
    = Local { local : LocalTable.Model }
    | Host { host : HostTable.Model }
    | Guest { guest : GuestTable.Model }


fromLocal : LocalTable.Model -> Model
fromLocal local =
    Local { local = local }


fromHost : HostTable.Model -> Model
fromHost host =
    Host { host = host }


fromGuest : GuestTable.Model -> Model
fromGuest guest =
    Guest { guest = guest }


localOf : Model -> Maybe LocalTable.Model
localOf model =
    case model of
        Local { local } ->
            Just local

        _ ->
            Nothing


hostOf : Model -> Maybe HostTable.Model
hostOf model =
    case model of
        Host { host } ->
            Just host

        _ ->
            Nothing


guestOf : Model -> Maybe GuestTable.Model
guestOf model =
    case model of
        Guest { guest } ->
            Just guest

        _ ->
            Nothing


matchOf : Model -> Maybe Match.Match
matchOf model =
    case model of
        Local { local } ->
            Just local.match

        Host { host } ->
            Just host.match

        Guest _ ->
            Nothing


snapshotOf : Model -> Maybe Snapshot
snapshotOf model =
    case model of
        Guest { guest } ->
            guest.guest.snap

        _ ->
            Nothing


mapLocal : (LocalTable.Model -> LocalTable.Model) -> Model -> Model
mapLocal f model =
    case model of
        Local { local } ->
            Local { local = f local }

        _ ->
            model


mapHost : (HostTable.Model -> HostTable.Model) -> Model -> Model
mapHost f model =
    case model of
        Host { host } ->
            Host { host = f host }

        _ ->
            model


mapGuest : (GuestTable.Model -> GuestTable.Model) -> Model -> Model
mapGuest f model =
    case model of
        Guest { guest } ->
            Guest { guest = f guest }

        _ ->
            model



-- MSG / OUT


type Msg
    = Rematch
    | QuitOrLeave


type Out
    = NoOut
    | RequestRematch
    | QuitToSetup
    | LeaveToLobby


type alias ViewConfig msg =
    { toMsg : Msg -> msg
    , motionMsg : Transition.AnimMsg -> msg
    , motion : Transition.AnimState
    , reducedMotion : Bool
    , settingsTk : Speed
    }



-- UPDATE


update : Msg -> Model -> ( Model, Cmd Msg, Out )
update msg model =
    case msg of
        Rematch ->
            case model of
                Guest _ ->
                    ( model, Cmd.none, NoOut )

                _ ->
                    ( model, Cmd.none, RequestRematch )

        QuitOrLeave ->
            case model of
                Local _ ->
                    ( model, Cmd.none, QuitToSetup )

                Host _ ->
                    ( model, Cmd.none, LeaveToLobby )

                Guest _ ->
                    ( model, Cmd.none, LeaveToLobby )


subscriptions : Model -> Sub Msg
subscriptions _ =
    Sub.none



-- VIEW


view : ViewConfig msg -> Model -> Html msg
view cfg model =
    case model of
        Local { local } ->
            viewMatch cfg
                { winnerName = local.winnerName
                , match = Just local.match
                , showRematch = True
                , mode = Setup.Local
                , fxOverlay = local.fxOverlay
                }

        Host { host } ->
            viewMatch cfg
                { winnerName = host.winnerName
                , match = Just host.match
                , showRematch = True
                , mode = Setup.Online
                , fxOverlay = host.fxOverlay
                }

        Guest { guest } ->
            viewGuest cfg guest


viewMatch :
    ViewConfig msg
    ->
        { winnerName : Maybe String
        , match : Maybe Match.Match
        , showRematch : Bool
        , mode : Setup.Mode
        , fxOverlay : Fx.Overlay
        }
    -> Html msg
viewMatch cfg state =
    let
        w =
            Maybe.withDefault "Nessuno" state.winnerName

        fxChrome =
            { fxOverlay = state.fxOverlay
            , motion = cfg.motion
            , reducedMotion = cfg.reducedMotion
            , settingsTk = cfg.settingsTk
            }
    in
    main_ [ Attr.class "shell" ]
        [ Shared.fxOverlays fxChrome cfg.motionMsg
        , div [ Attr.class "ov" ]
            [ div
                (Attr.class "modal"
                    :: Transition.attributes "modal" cfg.motion
                    ++ Transition.events cfg.motionMsg
                )
                [ h2 [] [ text "Partita finita" ]
                , p [] [ text ("Vince " ++ w ++ ".") ]
                , ol [ Attr.class "rank" ]
                    (case state.match of
                        Just m ->
                            Match.seats m
                                |> List.sortBy
                                    (\s ->
                                        if s.alive then
                                            -99

                                        else
                                            -s.outOrder
                                    )
                                |> List.map (\s -> li [] [ text s.name ])

                        Nothing ->
                            []
                    )
                , if state.showRematch then
                    button
                        [ Attr.type_ "button"
                        , Attr.class "big"
                        , Attr.id "again"
                        , Events.onClick (cfg.toMsg Rematch)
                        ]
                        [ text "Ancora una" ]

                  else
                    text ""
                , button
                    [ Attr.type_ "button"
                    , Attr.class "big"
                    , Events.onClick (cfg.toMsg QuitOrLeave)
                    ]
                    [ text
                        (case state.mode of
                            Setup.Online ->
                                "Esci dal tavolo"

                            Setup.Local ->
                                "Torna al setup"
                        )
                    ]
                ]
            ]
        ]


viewGuest : ViewConfig msg -> GuestTable.Model -> Html msg
viewGuest cfg guestModel =
    let
        snap =
            guestModel.guest.snap

        winnerName =
            guestModel.winnerName

        w =
            case snap of
                Just s ->
                    case s.go of
                        Just go ->
                            go.w

                        Nothing ->
                            Maybe.withDefault "Nessuno" winnerName

                Nothing ->
                    Maybe.withDefault "Nessuno" winnerName

        rank =
            case snap of
                Just s ->
                    case s.go of
                        Just go ->
                            go.rank

                        Nothing ->
                            List.map .n s.pl

                Nothing ->
                    []

        st =
            case snap of
                Just s ->
                    case s.go of
                        Just go ->
                            go.st

                        Nothing ->
                            ""

                Nothing ->
                    ""

        fxChrome =
            { fxOverlay = guestModel.fxOverlay
            , motion = cfg.motion
            , reducedMotion = cfg.reducedMotion
            , settingsTk = cfg.settingsTk
            }
    in
    main_ [ Attr.class "shell" ]
        [ Shared.fxOverlays fxChrome cfg.motionMsg
        , div [ Attr.class "ov" ]
            [ div
                (Attr.class "modal"
                    :: Transition.attributes "modal" cfg.motion
                    ++ Transition.events cfg.motionMsg
                )
                [ h2 [] [ text ("Vince " ++ w ++ "!") ]
                , p [] [ text "Ha stracciato la camicia a tutti." ]
                , ol [ Attr.class "rank" ]
                    (List.map (\n -> li [] [ text n ]) rank)
                , if String.isEmpty st then
                    text ""

                  else
                    p [ Attr.class "st" ] [ text st ]
                , p [ Attr.class "st" ] [ text "Se il banco fa la rivincita, la partita riparte da sola." ]
                , button
                    [ Attr.type_ "button"
                    , Attr.class "ghost"
                    , Events.onClick (cfg.toMsg QuitOrLeave)
                    ]
                    [ text "Esci dal tavolo" ]
                ]
            ]
        ]
