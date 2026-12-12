module MainTest exposing (tests)

import App.Screen as Screen
import Expect
import Main
import Page.Setup as Setup
import Test exposing (Test, describe, test)
import Test.Html.Query as Query
import Test.Html.Selector as Selector


tests : Test
tests =
    describe "Main root Model + Setup path"
        [ test "init view renders non-empty brand Html" <|
            \_ ->
                let
                    ( model, _ ) =
                        Main.init { reducedMotion = False }
                in
                Main.view model
                    |> Query.fromHtml
                    |> Query.has [ Selector.text "Jack U'Strazze" ]
        , test "root Model is { env, screen } on Setup" <|
            \_ ->
                let
                    ( model, _ ) =
                        Main.init { reducedMotion = False }
                in
                Expect.all
                    [ \_ -> Expect.equal False model.env.reducedMotion
                    , \_ ->
                        case Screen.query model.screen of
                            Screen.AtSetup _ ->
                                Expect.pass

                            _ ->
                                Expect.fail "expected AtSetup"
                    , \_ -> Expect.equal Nothing (Screen.match model.screen)
                    ]
                    ()
        , test "SetupMsg StartMatch moves Setup → local Table" <|
            \_ ->
                let
                    ( model0, _ ) =
                        Main.init { reducedMotion = False }

                    ( model1, _ ) =
                        Main.update (Main.SetupMsg Setup.StartMatch) model0
                in
                Expect.all
                    [ \_ ->
                        case Screen.query model1.screen of
                            Screen.AtTable (Screen.Local _) ->
                                Expect.pass

                            _ ->
                                Expect.fail "expected AtTable Local"
                    , \_ ->
                        case Screen.match model1.screen of
                            Just _ ->
                                Expect.pass

                            Nothing ->
                                Expect.fail "local Table should carry a Match"
                    ]
                    ()
        , test "SetupMsg SetMode Online moves Setup → Lobby with lobby chrome" <|
            \_ ->
                let
                    ( model0, _ ) =
                        Main.init { reducedMotion = False }

                    ( model1, _ ) =
                        Main.update (Main.SetupMsg (Setup.SetMode Setup.Online)) model0
                in
                Expect.all
                    [ \_ ->
                        case Screen.query model1.screen of
                            Screen.AtLobby _ ->
                                Expect.pass

                            _ ->
                                Expect.fail "expected AtLobby"
                    , \_ ->
                        Main.view model1
                            |> Query.fromHtml
                            |> Query.has [ Selector.id "create", Selector.text "Crea un tavolo" ]
                    ]
                    ()
        ]
