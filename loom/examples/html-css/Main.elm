module Main exposing (main)

import Browser
import Html exposing (Html)
import Html.Attributes as Attr
import Loom.Button as Button
import Loom.Dialog as Dialog
import Loom.Effect as Effect exposing (Effect)
import Loom.Name exposing (Name(..))
import Loom.Popover as Popover
import Loom.Tabs as Tabs
import Ui.Theme.Button as ThemeButton
import Ui.Theme.Dialog as ThemeDialog
import Ui.Theme.Popover as ThemePopover
import Ui.Theme.Tabs as ThemeTabs


main : Program () Model Msg
main =
    Browser.element
        { init = \_ -> ( init, Cmd.none )
        , update = update
        , view = view
        , subscriptions = \_ -> Sub.none
        }


type Tab
    = Overview
    | Details
    | Settings


type alias Model =
    { tab : Tab
    , clicks : Int
    }


init : Model
init =
    { tab = Overview
    , clicks = 0
    }


type Msg
    = Loom (Effect Msg)
    | SelectTab Tab
    | ButtonPressed


update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    case msg of
        Loom effect ->
            ( model, Effect.perform Loom effect )

        SelectTab tab ->
            ( { model | tab = tab }, Cmd.none )

        ButtonPressed ->
            ( { model | clicks = model.clicks + 1 }, Cmd.none )


tabKey : Tab -> String
tabKey tab =
    case tab of
        Overview ->
            "overview"

        Details ->
            "details"

        Settings ->
            "settings"


tabLabel : Tab -> String
tabLabel tab =
    case tab of
        Overview ->
            "Overview"

        Details ->
            "Details"

        Settings ->
            "Settings"


view : Model -> Html Msg
view model =
    let
        tabs =
            Tabs.config
                { id = "demo-tabs"
                , name = Label "Demo sections"
                , items = [ Overview, Details, Settings ]
                , toKey = tabKey
                , selected = model.tab
                , onSelect = SelectTab
                , toMsg = Loom
                }

        popover =
            Popover.config { id = "demo-popover" }

        dialog =
            Dialog.config { id = "demo-dialog" }
                |> Dialog.withDescription
                |> Dialog.withLightDismiss
    in
    Html.main_ [ Attr.class "demo" ]
        [ Html.h1 [] [ Html.text "Loom html-css demo" ]
        , Html.section []
            [ Html.h2 [] [ Html.text "Tabs" ]
            , Html.div (Tabs.root tabs ++ ThemeTabs.root {})
                [ Html.div (Tabs.list tabs ++ ThemeTabs.list {})
                    (List.map
                        (\tab ->
                            Html.button
                                (Tabs.trigger tabs tab ++ ThemeTabs.trigger {})
                                [ Html.text (tabLabel tab) ]
                        )
                        [ Overview, Details, Settings ]
                    )
                , Html.div (Tabs.panel tabs Overview ++ ThemeTabs.panel {})
                    [ Html.text "Overview — themed tabs with keyboard support." ]
                , Html.div (Tabs.panel tabs Details ++ ThemeTabs.panel {})
                    [ Html.text "Details panel content." ]
                , Html.div (Tabs.panel tabs Settings ++ ThemeTabs.panel {})
                    [ Html.text "Settings panel content." ]
                ]
            ]
        , Html.section []
            [ Html.h2 [] [ Html.text "Buttons" ]
            , Html.p [] [ Html.text ("Clicks: " ++ String.fromInt model.clicks) ]
            , Html.div [ Attr.class "demo-row" ]
                [ themedButton ThemeButton.Primary ThemeButton.Md "Primary md"
                , themedButton ThemeButton.Ghost ThemeButton.Md "Ghost md"
                , themedButton ThemeButton.Primary ThemeButton.Sm "Primary sm"
                , Html.button
                    (Button.attributes
                        (Button.config { onPress = ButtonPressed }
                            |> Button.withDisabled True
                        )
                        ++ ThemeButton.root
                            { intent = ThemeButton.Primary
                            , size = ThemeButton.Md
                            }
                    )
                    [ Html.text "Disabled" ]
                ]
            ]
        , Html.section []
            [ Html.h2 [] [ Html.text "Popover" ]
            , Html.div []
                [ Html.button
                    (Popover.trigger popover ++ ThemePopover.trigger {})
                    [ Html.text "Open popover" ]
                , Html.div (Popover.popup popover ++ ThemePopover.popup {})
                    [ Html.text "Popover content (native Popover API)." ]
                ]
            ]
        , Html.section []
            [ Html.h2 [] [ Html.text "Dialog" ]
            , Html.div []
                [ Html.button
                    (Dialog.trigger dialog ++ ThemeDialog.trigger {})
                    [ Html.text "Open dialog" ]
                , Html.node "dialog"
                    (Dialog.popup dialog ++ ThemeDialog.popup {})
                    [ Html.h2 (Dialog.title dialog ++ ThemeDialog.title {})
                        [ Html.text "Confirm action" ]
                    , Html.p
                        (Dialog.description dialog ++ ThemeDialog.description {})
                        [ Html.text "This dialog uses the native dialog element." ]
                    , Html.button
                        (Dialog.close dialog ++ ThemeDialog.close {})
                        [ Html.text "Close" ]
                    ]
                ]
            ]
        ]


themedButton : ThemeButton.Intent -> ThemeButton.Size -> String -> Html Msg
themedButton intent size label =
    Html.button
        (Button.attributes (Button.config { onPress = ButtonPressed })
            ++ ThemeButton.root { intent = intent, size = size }
        )
        [ Html.text label ]
