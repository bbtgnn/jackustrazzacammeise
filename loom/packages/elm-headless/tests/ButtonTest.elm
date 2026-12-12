module ButtonTest exposing (suite)

import Expect
import Html
import Html.Attributes as Attr
import Json.Encode as Encode
import Loom.Button as Button
import Test exposing (Test, describe, test)
import Test.Html.Event as Event
import Test.Html.Query as Query
import Test.Html.Selector as Selector


type Msg
    = Pressed


render : (Button.Config Msg -> Button.Config Msg) -> Query.Single Msg
render configure =
    Html.button (Button.attributes (configure (Button.config { onPress = Pressed }))) []
        |> Query.fromHtml


renderDiv : (Button.Config Msg -> Button.Config Msg) -> Query.Single Msg
renderDiv configure =
    Html.div (Button.attributes (configure (Button.config { onPress = Pressed }))) []
        |> Query.fromHtml


press : String -> Query.Single Msg -> Event.Event Msg
press key =
    Event.simulate (Event.custom "keydown" (Encode.object [ ( "key", Encode.string key ) ]))


expectIgnored : Event.Event Msg -> Expect.Expectation
expectIgnored event =
    case Event.toResult event of
        Ok _ ->
            Expect.fail "expected no handler"

        Err _ ->
            Expect.pass


suite : Test
suite =
    describe "Loom.Button"
        [ test "defaults to type=button so it never submits a form by accident" <|
            \_ -> render identity |> Query.has [ Selector.attribute (Attr.type_ "button") ]
        , test "emits data-scope and data-part" <|
            \_ ->
                render identity
                    |> Query.has
                        [ Selector.attribute (Attr.attribute "data-scope" "button")
                        , Selector.attribute (Attr.attribute "data-part" "root")
                        ]
        , test "click presses" <|
            \_ -> render identity |> Event.simulate Event.click |> Event.expect Pressed
        , test "disabled uses the native attribute and marks data-disabled" <|
            \_ ->
                render (Button.withDisabled True)
                    |> Query.has
                        [ Selector.attribute (Attr.disabled True)
                        , Selector.attribute (Attr.attribute "data-disabled" "")
                        ]
        , test "focusable when disabled uses aria-disabled and ignores clicks" <|
            \_ ->
                let
                    button =
                        render (Button.withDisabled True >> Button.withFocusableWhenDisabled)
                in
                case Event.toResult (Event.simulate Event.click button) of
                    Ok _ ->
                        Expect.fail "expected click to be ignored when aria-disabled"

                    Err _ ->
                        button
                            |> Query.has
                                [ Selector.attribute (Attr.disabled False)
                                , Selector.attribute (Attr.attribute "aria-disabled" "true")
                                ]
        , test "label names icon-only buttons" <|
            \_ ->
                render (Button.withLabel "Close")
                    |> Query.has [ Selector.attribute (Attr.attribute "aria-label" "Close") ]
        , describe "non-native"
            [ test "gets role and tab stop" <|
                \_ ->
                    renderDiv (Button.withNonNative Button.Generic)
                        |> Query.has
                            [ Selector.attribute (Attr.attribute "role" "button")
                            , Selector.attribute (Attr.tabindex 0)
                            ]
            , test "Enter and Space press" <|
                \_ ->
                    renderDiv (Button.withNonNative Button.Generic)
                        |> press "Enter"
                        |> Event.expect Pressed
            , test "Space presses" <|
                \_ ->
                    renderDiv (Button.withNonNative Button.Generic)
                        |> press " "
                        |> Event.expect Pressed
            , test "Link gets role=button and Space activates" <|
                \_ ->
                    let
                        link =
                            renderDiv (Button.withNonNative Button.Link)
                    in
                    Expect.all
                        [ \_ ->
                            link
                                |> Query.has [ Selector.attribute (Attr.attribute "role" "button") ]
                        , \_ -> link |> press " " |> Event.expect Pressed
                        , \_ -> link |> press "Enter" |> expectIgnored
                        ]
                        ()
            ]
        ]
