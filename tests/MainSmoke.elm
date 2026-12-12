module MainSmoke exposing (tests)

import Main
import Test exposing (Test, describe, test)
import Test.Html.Query as Query
import Test.Html.Selector as Selector


tests : Test
tests =
    describe "Main init Html"
        [ test "init view renders non-empty brand Html" <|
            \_ ->
                let
                    ( model, _ ) =
                        Main.init { reducedMotion = False }
                in
                Main.view model
                    |> Query.fromHtml
                    |> Query.has [ Selector.text "Jack U'Strazze" ]
        ]
