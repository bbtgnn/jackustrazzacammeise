module Main exposing (Model, Msg(..), Mode(..), init, main, update, view)

import Browser
import Domain
import Html exposing (Html, br, button, div, h1, h2, main_, p, section, text)
import Html.Attributes as Attr
import Html.Events as Events
import Ports


main : Program () Model Msg
main =
    Browser.element
        { init = init
        , update = update
        , view = view
        , subscriptions = subscriptions
        }


type Mode
    = Local
    | Online


type alias Model =
    { mode : Mode
    }


type Msg
    = SetMode Mode
    | PeerIgnored
    | MediaIgnored
    | SettingsIgnored


init : () -> ( Model, Cmd Msg )
init _ =
    ( { mode = Local }
    , Cmd.none
    )


update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    case msg of
        SetMode mode ->
            ( { model | mode = mode }, Cmd.none )

        PeerIgnored ->
            ( model, Cmd.none )

        MediaIgnored ->
            ( model, Cmd.none )

        SettingsIgnored ->
            ( model, Cmd.none )


subscriptions : Model -> Sub Msg
subscriptions _ =
    Sub.batch
        [ Ports.peerSub (\_ -> PeerIgnored)
        , Ports.mediaSub (\_ -> MediaIgnored)
        , Ports.settingsLoaded (\_ -> SettingsIgnored)
        ]


view : Model -> Html Msg
view model =
    main_ [ Attr.id "setup", Attr.class "shell", Attr.attribute "aria-label" Domain.brand ]
        [ section [ Attr.class "hero" ]
            [ div [ Attr.class "fan", Attr.attribute "aria-hidden" "true" ]
                [ div [ Attr.class "card jk" ] [ text "JOLLY" ]
                , div [ Attr.class "card red" ] [ text "J♦" ]
                , div [ Attr.class "card rg" ] [ text "§" ]
                ]
            , h1 []
                [ text "Jack U'Strazze"
                , br [] []
                , text "Cammeise"
                ]
            , p [ Attr.class "lead" ]
                [ text "Da 2 a 10 giocatori, due mazzi da Scala 40 con i jolly e le carte regolamento. Giochi contro la CPU, passandovi il telefono oppure online, ognuno dal suo." ]
            ]
        , section [ Attr.class "panel" ]
            [ div [ Attr.class "seg mode", Attr.id "mode" ]
                [ modeButton Local "Su questo telefono" (model.mode == Local)
                , modeButton Online "Gioca online" (model.mode == Online)
                ]
            , modePanel model
            ]
        ]


modeButton : Mode -> String -> Bool -> Html Msg
modeButton mode label pressed =
    button
        [ Attr.type_ "button"
        , Attr.attribute "aria-pressed"
            (if pressed then
                "true"

             else
                "false"
            )
        , Events.onClick (SetMode mode)
        ]
        [ text label ]


modePanel : Model -> Html Msg
modePanel model =
    case model.mode of
        Local ->
            div [ Attr.class "opt", Attr.id "localp" ]
                [ h2 [] [ text "Giocatori" ]
                , p [ Attr.class "note" ]
                    [ text "Tocca CPU o Umano per decidere chi gioca davvero. Con più umani vi passate il telefono." ]
                ]

        Online ->
            div [ Attr.class "opt", Attr.id "onlinep" ]
                [ h2 [] [ text "Gioca online" ]
                , p [ Attr.class "note" ]
                    [ text "Ognuno gioca dal suo telefono. Chi crea il tavolo fa da banco: tiene la partita e deve restare con la pagina aperta fino alla fine." ]
                ]
