module Page.Setup exposing
    ( Intent(..)
    , Mode(..)
    , Model
    , Msg(..)
    , init
    , update
    , view
    )

{-| Local setup form: Model/Msg/update/view.
Form msgs stay here; StartLocal / EnterLobby Intents carry transition payloads for Route.
-}

import Html exposing (Html, br, button, div, h1, h2, input, main_, p, section, span, text)
import Html.Attributes as Attr
import Html.Events as Events
import Page.Lobby as Lobby
import Page.Table.Local as LocalTable
import Settings exposing (Settings, Speed)
import Ui.Seg as Seg



-- MODEL


type Mode
    = Local
    | Online


type alias Model =
    { mode : Mode
    , settings : Settings
    }


init : Model
init =
    { mode = Local
    , settings = Settings.defaults
    }



-- MSG / INTENT


type Msg
    = SetMode Mode
    | IncPlayers
    | DecPlayers
    | NameInput Int String
    | ToggleCpu Int
    | SetSpeed Speed
    | SetTk Speed
    | SetAuto Bool
    | SetSound Bool
    | IncMin
    | DecMin
    | StartMatch


type Intent
    = NoIntent
    | PersistSettings
    | StartLocal LocalTable.Model (List LocalTable.Effect)
    | EnterLobby Lobby.Model



-- UPDATE


update : { seed : Int } -> Msg -> Model -> ( Model, Intent )
update ctx msg model =
    case msg of
        SetMode Local ->
            ( { model
                | mode = Local
                , settings = setMode Local model.settings
              }
            , PersistSettings
            )

        SetMode Online ->
            let
                settings1 =
                    setMode Online model.settings

                lobby =
                    Lobby.init { oname = settings1.oname, seed = ctx.seed }
            in
            ( { model | settings = settings1 }, EnterLobby lobby )

        IncPlayers ->
            ( setCount (List.length model.settings.players + 1) model, PersistSettings )

        DecPlayers ->
            ( setCount (List.length model.settings.players - 1) model, PersistSettings )

        NameInput i name ->
            ( mapPlayer i (\p -> { p | name = String.left 12 name }) model, PersistSettings )

        ToggleCpu i ->
            ( mapPlayer i (\p -> { p | cpu = not p.cpu }) model, PersistSettings )

        SetSpeed speed ->
            ( mapSettings (\s -> { s | speed = speed }) model, PersistSettings )

        SetTk tk ->
            ( mapSettings (\s -> { s | tk = tk }) model, PersistSettings )

        SetAuto auto ->
            ( mapSettings (\s -> { s | auto = auto }) model, PersistSettings )

        SetSound sound ->
            ( mapSettings (\s -> { s | sound = sound }) model, PersistSettings )

        IncMin ->
            ( bumpMin 1 model, PersistSettings )

        DecMin ->
            ( bumpMin -1 model, PersistSettings )

        StartMatch ->
            if model.mode /= Local then
                ( model, NoIntent )

            else
                let
                    cfg =
                        { settings = model.settings
                        , autoForSeat = \_ -> model.settings.auto
                        }

                    ( local1, effects ) =
                        LocalTable.begin cfg ctx.seed
                in
                ( model, StartLocal local1 effects )



-- VIEW


view : (Msg -> msg) -> Model -> Html msg
view toMsg model =
    let
        s =
            model.settings

        n =
            List.length s.players

        band =
            defaultMin n

        mins =
            Maybe.withDefault band s.min
    in
    main_ [ Attr.id "setup", Attr.class "shell", Attr.attribute "aria-label" "Jack U'Strazze Cammeise" ]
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
                [ modeButton toMsg Local "Su questo telefono" (model.mode == Local)
                , modeButton toMsg Online "Gioca online" False
                ]
            , div [ Attr.class "opt", Attr.id "localp" ]
                [ h2 [] [ text "Giocatori" ]
                , div [ Attr.class "stp" ]
                    [ button [ Attr.type_ "button", Attr.attribute "aria-label" "Meno giocatori", Events.onClick (toMsg DecPlayers) ] [ text "−" ]
                    , Html.node "output" [ Attr.id "np" ] [ text (String.fromInt n) ]
                    , button [ Attr.type_ "button", Attr.attribute "aria-label" "Più giocatori", Events.onClick (toMsg IncPlayers) ] [ text "+" ]
                    ]
                , div [ Attr.id "plist", Attr.class "opt" ]
                    (List.indexedMap (playerRow toMsg) s.players)
                , p [ Attr.class "note" ]
                    [ text "Tocca CPU o Umano per decidere chi gioca davvero. Con più umani vi passate il telefono." ]
                ]
            , div [ Attr.id "timerp", Attr.class "opt" ]
                [ h2 [] [ text "Timer" ]
                , div [ Attr.class "stp" ]
                    [ button [ Attr.type_ "button", Attr.attribute "aria-label" "Meno minuti", Events.onClick (toMsg DecMin) ] [ text "−" ]
                    , Html.node "output" [ Attr.id "tmin" ] [ text (String.fromInt mins ++ " min") ]
                    , button [ Attr.type_ "button", Attr.attribute "aria-label" "Più minuti", Events.onClick (toMsg IncMin) ] [ text "+" ]
                    ]
                , p [ Attr.class "note", Attr.id "tnote" ]
                    [ text ("Da regolamento con " ++ String.fromInt n ++ " giocatori: " ++ String.fromInt band ++ " minuti.") ]
                ]
            , h2 [] [ text "Opzioni" ]
            , Seg.speedSeg "Velocità della CPU" s.speed (toMsg << SetSpeed)
            , Seg.speedSeg "Velocità delle prese" s.tk (toMsg << SetTk)
            , div [ Attr.class "opt", Attr.id "autop" ]
                [ span [] [ text "Il tuo scarto" ]
                , div [ Attr.class "seg" ]
                    [ Seg.segBool False "Tocchi tu" (not s.auto) (toMsg (SetAuto False))
                    , Seg.segBool True "Automatico" s.auto (toMsg (SetAuto True))
                    ]
                ]
            , div [ Attr.class "opt" ]
                [ span [] [ text "Suoni" ]
                , div [ Attr.class "seg" ]
                    [ Seg.segBool True "Sì" s.sound (toMsg (SetSound True))
                    , Seg.segBool False "No" (not s.sound) (toMsg (SetSound False))
                    ]
                ]
            , button [ Attr.type_ "button", Attr.id "go", Attr.class "big", Events.onClick (toMsg StartMatch) ] [ text "Si gioca!" ]
            ]
        ]


playerRow : (Msg -> msg) -> Int -> Settings.PlayerSetup -> Html msg
playerRow toMsg i p =
    div [ Attr.class "prow" ]
        [ input
            [ Attr.class "tx"
            , Attr.type_ "text"
            , Attr.value p.name
            , Attr.maxlength 12
            , Attr.attribute "aria-label" ("Nome giocatore " ++ String.fromInt (i + 1))
            , Events.onInput (\name -> toMsg (NameInput i name))
            ]
            []
        , button
            [ Attr.type_ "button"
            , Attr.classList [ ( "tog", True ), ( "on", not p.cpu ) ]
            , Events.onClick (toMsg (ToggleCpu i))
            ]
            [ text
                (if p.cpu then
                    "CPU"

                 else
                    "Umano"
                )
            ]
        ]


modeButton : (Msg -> msg) -> Mode -> String -> Bool -> Html msg
modeButton toMsg mode label pressed =
    button
        [ Attr.type_ "button"
        , Attr.attribute "aria-pressed"
            (if pressed then
                "true"

             else
                "false"
            )
        , Events.onClick (toMsg (SetMode mode))
        ]
        [ text label ]



-- HELPERS


setMode : Mode -> Settings -> Settings
setMode mode s =
    { s
        | mode =
            case mode of
                Local ->
                    "local"

                Online ->
                    "online"
    }


mapSettings : (Settings -> Settings) -> Model -> Model
mapSettings f model =
    { model | settings = f model.settings }


setCount : Int -> Model -> Model
setCount n model =
    { model | settings = Settings.clampRoster n model.settings }


mapPlayer : Int -> (Settings.PlayerSetup -> Settings.PlayerSetup) -> Model -> Model
mapPlayer i f model =
    let
        s =
            model.settings

        players =
            List.indexedMap
                (\j p ->
                    if j == i then
                        f p

                    else
                        p
                )
                s.players
    in
    { model | settings = { s | players = players } }


bumpMin : Int -> Model -> Model
bumpMin delta model =
    let
        s =
            model.settings

        n =
            List.length s.players

        band =
            defaultMin n

        cur =
            Maybe.withDefault band s.min

        next =
            clamp 1 30 (cur + delta)
    in
    { model | settings = { s | min = Just next } }


defaultMin : Int -> Int
defaultMin n =
    if n <= 2 then
        8

    else if n <= 5 then
        10

    else if n <= 8 then
        12

    else
        15
