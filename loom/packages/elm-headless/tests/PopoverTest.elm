module PopoverTest exposing (suite)

import Expect
import Html
import Html.Attributes as Attr
import Json.Encode as Encode
import Loom.Popover as Popover
import Test exposing (Test, describe, test)
import Test.Html.Event as Event
import Test.Html.Query as Query
import Test.Html.Selector as Selector


type Msg
    = Toggled Bool


base : Popover.Config Msg
base =
    Popover.config { id = "filters" }


view : Popover.Config Msg -> Html.Html Msg
view popover =
    Html.div []
        [ Html.button (Popover.trigger popover) [ Html.text "Filters" ]
        , Html.div (Popover.popup popover) []
        ]


trigger : Popover.Config Msg -> Query.Single Msg
trigger popover =
    view popover
        |> Query.fromHtml
        |> Query.find [ Selector.attribute (Attr.attribute "data-part" "trigger") ]


popup : Popover.Config Msg -> Query.Single Msg
popup popover =
    view popover
        |> Query.fromHtml
        |> Query.find [ Selector.id "filters" ]


toggle : String -> Query.Single Msg -> Event.Event Msg
toggle newState =
    Event.simulate (Event.custom "toggle" (Encode.object [ ( "newState", Encode.string newState ) ]))


expectIgnored : Event.Event Msg -> Expect.Expectation
expectIgnored event =
    case Event.toResult event of
        Ok _ ->
            Expect.fail "expected no handler"

        Err _ ->
            Expect.pass


suite : Test
suite =
    describe "Loom.Popover"
        [ test "trigger defaults to popovertarget and presence attributes" <|
            \_ ->
                Expect.all
                    [ \popover ->
                        trigger popover
                            |> Query.has
                                [ Selector.attribute (Attr.attribute "data-scope" "popover")
                                , Selector.attribute (Attr.attribute "data-part" "trigger")
                                , Selector.attribute (Attr.type_ "button")
                                , Selector.attribute (Attr.attribute "popovertarget" "filters")
                                ]
                    , \popover ->
                        trigger popover
                            |> Query.hasNot
                                [ Selector.attribute (Attr.attribute "commandfor" "filters")
                                , Selector.attribute (Attr.attribute "command" "toggle-popover")
                                ]
                    ]
                    base
        , test "trigger with Command invoker uses commandfor" <|
            \_ ->
                let
                    popover =
                        base |> Popover.withInvoker Popover.Command
                in
                Expect.all
                    [ \_ ->
                        trigger popover
                            |> Query.has
                                [ Selector.attribute (Attr.attribute "commandfor" "filters")
                                , Selector.attribute (Attr.attribute "command" "toggle-popover")
                                ]
                    , \_ ->
                        trigger popover
                            |> Query.hasNot [ Selector.attribute (Attr.attribute "popovertarget" "filters") ]
                    ]
                    ()
        , test "popup defaults to auto mode with presence attributes" <|
            \_ ->
                popup base
                    |> Query.has
                        [ Selector.attribute (Attr.attribute "data-scope" "popover")
                        , Selector.attribute (Attr.attribute "data-part" "popup")
                        , Selector.attribute (Attr.id "filters")
                        , Selector.attribute (Attr.attribute "popover" "auto")
                        ]
        , test "withMode Manual sets popover=manual" <|
            \_ ->
                base
                    |> Popover.withMode Popover.Manual
                    |> popup
                    |> Query.has [ Selector.attribute (Attr.attribute "popover" "manual") ]
        , test "trigger popovertarget equals popup id" <|
            \_ ->
                Expect.all
                    [ \popover ->
                        trigger popover
                            |> Query.has [ Selector.attribute (Attr.attribute "popovertarget" "filters") ]
                    , \popover ->
                        popup popover |> Query.has [ Selector.attribute (Attr.id "filters") ]
                    ]
                    base
        , test "Command invoker commandfor equals popup id" <|
            \_ ->
                let
                    popover =
                        base |> Popover.withInvoker Popover.Command
                in
                Expect.all
                    [ \_ ->
                        trigger popover
                            |> Query.has [ Selector.attribute (Attr.attribute "commandfor" "filters") ]
                    , \_ ->
                        popup popover |> Query.has [ Selector.attribute (Attr.id "filters") ]
                    ]
                    ()
        , test "without withOnToggle a toggle event produces no message" <|
            \_ -> popup base |> toggle "open" |> expectIgnored
        , test "withOnToggle maps open and closed newState" <|
            \_ ->
                let
                    popover =
                        base |> Popover.withOnToggle Toggled
                in
                Expect.all
                    [ \_ -> popup popover |> toggle "open" |> Event.expect (Toggled True)
                    , \_ -> popup popover |> toggle "closed" |> Event.expect (Toggled False)
                    ]
                    ()
        , test "withOnToggle ignores a payload without newState" <|
            \_ ->
                base
                    |> Popover.withOnToggle Toggled
                    |> popup
                    |> Event.simulate (Event.custom "toggle" (Encode.object []))
                    |> expectIgnored
        , test "popup has no data-open" <|
            \_ ->
                popup base
                    |> Query.hasNot [ Selector.attribute (Attr.attribute "data-open" "") ]
        , test "reference integrity with an id that needs sanitizing" <|
            \_ ->
                let
                    rawId =
                        "fil ters.1"

                    sanitizedId =
                        "fil_ters_1"

                    defaultPopover =
                        Popover.config { id = rawId }

                    commandPopover =
                        defaultPopover |> Popover.withInvoker Popover.Command

                    rendered configure =
                        Html.div []
                            [ Html.button (Popover.trigger configure) []
                            , Html.div (Popover.popup configure) []
                            ]
                            |> Query.fromHtml
                in
                Expect.all
                    [ \_ ->
                        rendered defaultPopover
                            |> Query.find [ Selector.attribute (Attr.attribute "data-part" "popup") ]
                            |> Query.has [ Selector.attribute (Attr.id sanitizedId) ]
                    , \_ ->
                        rendered defaultPopover
                            |> Query.find [ Selector.attribute (Attr.attribute "data-part" "trigger") ]
                            |> Query.has [ Selector.attribute (Attr.attribute "popovertarget" sanitizedId) ]
                    , \_ ->
                        rendered commandPopover
                            |> Query.find [ Selector.attribute (Attr.attribute "data-part" "trigger") ]
                            |> Query.has [ Selector.attribute (Attr.attribute "commandfor" sanitizedId) ]
                    ]
                    ()
        ]
