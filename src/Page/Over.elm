module Page.Over exposing
    ( GuestResult
    , HostResult
    , LocalResult
    , Model(..)
    , Msg
    , Out(..)
    , RematchSeed
    , ViewConfig
    , fromGuest
    , fromHost
    , fromLocal
    , hydrateGuest
    , hydrateHost
    , update
    , view
    )

{-| Result screen for Local / Host / Guest. Owns rematch / quit / leave intents.

Projects Table endings into a slim Result (+ Host rematch seed); does not hang
full Local/Host/Guest Table models.

-}

import Anim.Engine.Transition as Transition
import Domain.Match as Match
import Fx.Overlay exposing (Overlay)
import Html exposing (Html, button, div, h2, li, main_, ol, p, text)
import Html.Attributes as Attr
import Html.Events as Events
import Online.HostRules as Host
import Online.Presence as OnlinePresence
import Online.Protocol exposing (Snapshot)
import Page.Setup as Setup
import Page.Table.Guest as GuestTable
import Page.Table.Host as HostTable
import Page.Table.Local as LocalTable
import Settings exposing (Speed)
import Ui.FxView as FxView



-- MODEL


type alias LocalResult =
    { winnerName : Maybe String
    , match : Match.Match
    , fxOverlay : Overlay
    }


{-| Fields HostLink.rematch needs besides Result.match (seat names / presence plans).
-}
type alias RematchSeed =
    { presence : OnlinePresence.Presence
    , bindings : List Host.Binding
    , cpuFill : Int
    , scheduleId : Int
    , fxGen : Int
    }


type alias HostResult =
    { winnerName : Maybe String
    , match : Match.Match
    , fxOverlay : Overlay
    , rematch : RematchSeed
    }


type alias GuestResult =
    { winnerName : Maybe String
    , snap : Maybe Snapshot
    , fxOverlay : Overlay
    , presence : OnlinePresence.Presence
    }


type Model
    = Local LocalResult
    | Host HostResult
    | Guest GuestResult


fromLocal : LocalTable.Model -> Model
fromLocal local =
    Local
        { winnerName = local.pacing.winnerName
        , match = local.pacing.match
        , fxOverlay = local.pacing.fxOverlay
        }


fromHost : HostTable.Model -> Model
fromHost host =
    Host
        { winnerName = host.pacing.winnerName
        , match = host.pacing.match
        , fxOverlay = host.pacing.fxOverlay
        , rematch =
            { presence = host.presence
            , bindings = host.host.bindings
            , cpuFill = host.host.cpuFill
            , scheduleId = host.pacing.scheduleId
            , fxGen = host.pacing.fxGen
            }
        }


fromGuest : GuestTable.Model -> Model
fromGuest guest =
    Guest
        { winnerName = guest.chrome.winnerName
        , snap = guest.guest.snap
        , fxOverlay = guest.chrome.fxOverlay
        , presence = guest.presence
        }


{-| Rebuild a Host Table stub from Result + RematchSeed for HostLink.rematch / leave.
-}
hydrateHost : HostResult -> HostTable.Model
hydrateHost result =
    let
        seed =
            result.rematch

        base =
            let
                empty =
                    HostTable.emptyModel
            in
            { empty | presence = seed.presence }

        pacing0 =
            base.pacing
    in
    { base
        | pacing =
            { pacing0
                | match = result.match
                , winnerName = result.winnerName
                , fxOverlay = result.fxOverlay
                , scheduleId = seed.scheduleId
                , fxGen = seed.fxGen
            }
        , host =
            let
                h =
                    base.host
            in
            { h | bindings = seed.bindings, cpuFill = seed.cpuFill }
    }


{-| Rebuild a Guest Table model from Result so Over can run GuestLink peer I/O.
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
    let
        chrome =
            base.chrome
    in
    { base
        | presence = result.presence
        , chrome =
            { chrome
                | winnerName = result.winnerName
                , fxOverlay = result.fxOverlay
            }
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
        , fxOverlay : Overlay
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
        [ FxView.fxOverlays fxChrome cfg.motionMsg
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
        [ FxView.fxOverlays fxChrome cfg.motionMsg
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
