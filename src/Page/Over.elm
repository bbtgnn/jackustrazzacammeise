module Page.Over exposing
    ( GuestResult
    , HostResult
    , LocalResult
    , Model(..)
    , Msg(..)
    , Out(..)
    , RematchSeed
    , ViewConfig
    , fromGuest
    , fromHost
    , fromLocal
    , hydrateGuest
    , hydrateHost
    , subscriptions
    , update
    , view
    )

{-| Result screen for Local / Host / Guest. Owns rematch / quit / leave intents.

Projects Table endings into a slim Result (+ Host rematch seed); does not hang
full Local/Host/Guest Table models.
-}

import Anim.Engine.Transition as Transition
import Domain.Match as Match
import Html exposing (Html, button, div, h2, li, main_, ol, p, text)
import Html.Attributes as Attr
import Html.Events as Events
import Local.Fx as Fx
import Local.Settings exposing (Speed)
import Online.Host as Host
import Online.Protocol exposing (Snapshot)
import Online.Session as OnlineSession
import Page.Setup as Setup
import Page.Table.Guest as GuestTable
import Page.Table.Host as HostTable
import Page.Table.Local as LocalTable
import Page.Table.Shared as Shared



-- MODEL


type alias LocalResult =
    { winnerName : Maybe String
    , match : Match.Match
    , fxOverlay : Fx.Overlay
    }


{-| Fields HostOut.rematch needs besides Result.match (seat names / presence plans).
-}
type alias RematchSeed =
    { session : OnlineSession.Model
    , bindings : List Host.Binding
    , cpuFill : Int
    , scheduleId : Int
    , fxGen : Int
    }


type alias HostResult =
    { winnerName : Maybe String
    , match : Match.Match
    , fxOverlay : Fx.Overlay
    , rematch : RematchSeed
    }


type alias GuestResult =
    { winnerName : Maybe String
    , snap : Maybe Snapshot
    , fxOverlay : Fx.Overlay
    , session : OnlineSession.Model
    }


type Model
    = Local LocalResult
    | Host HostResult
    | Guest GuestResult


fromLocal : LocalTable.Model -> Model
fromLocal local =
    Local
        { winnerName = local.winnerName
        , match = local.match
        , fxOverlay = local.fxOverlay
        }


fromHost : HostTable.Model -> Model
fromHost host =
    Host
        { winnerName = host.winnerName
        , match = host.match
        , fxOverlay = host.fxOverlay
        , rematch =
            { session = HostTable.sessionOf host
            , bindings = host.bindings
            , cpuFill = host.cpuFill
            , scheduleId = host.scheduleId
            , fxGen = host.fxGen
            }
        }


fromGuest : GuestTable.Model -> Model
fromGuest guest =
    Guest
        { winnerName = guest.winnerName
        , snap = guest.guest.snap
        , fxOverlay = guest.fxOverlay
        , session = GuestTable.sessionOf guest
        }


{-| Rebuild a Host Table stub from Result + RematchSeed for HostOut.rematch / leave.
-}
hydrateHost : HostResult -> HostTable.Model
hydrateHost result =
    let
        seed =
            result.rematch

        base =
            HostTable.withSession seed.session HostTable.emptyModel
    in
    { base
        | match = result.match
        , winnerName = result.winnerName
        , fxOverlay = result.fxOverlay
        , bindings = seed.bindings
        , cpuFill = seed.cpuFill
        , scheduleId = seed.scheduleId
        , fxGen = seed.fxGen
    }


{-| Rebuild a Guest Table model from Result so Over can run GuestOut peer I/O.
-}
hydrateGuest : GuestResult -> GuestTable.Model
hydrateGuest result =
    let
        base =
            case result.snap of
                Just snap ->
                    GuestTable.withSnapshot snap

                Nothing ->
                    GuestTable.emptyModel
    in
    GuestTable.withSession result.session
        { base
            | winnerName = result.winnerName
            , fxOverlay = result.fxOverlay
        }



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
        Local local ->
            viewMatch cfg
                { winnerName = local.winnerName
                , match = Just local.match
                , showRematch = True
                , mode = Setup.Local
                , fxOverlay = local.fxOverlay
                }

        Host host ->
            viewMatch cfg
                { winnerName = host.winnerName
                , match = Just host.match
                , showRematch = True
                , mode = Setup.Online
                , fxOverlay = host.fxOverlay
                }

        Guest guest ->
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


viewGuest : ViewConfig msg -> GuestResult -> Html msg
viewGuest cfg guestResult =
    let
        snap =
            guestResult.snap

        winnerName =
            guestResult.winnerName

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
            { fxOverlay = guestResult.fxOverlay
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
