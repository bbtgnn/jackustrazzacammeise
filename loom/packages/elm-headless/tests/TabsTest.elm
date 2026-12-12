module TabsTest exposing (suite)

import Expect
import Html exposing (Html)
import Html.Attributes as Attr
import Json.Encode as Encode
import Loom.Effect as Effect exposing (Effect)
import Loom.Name exposing (Name(..))
import Loom.Tabs as Tabs
import Test exposing (Test, describe, test)
import Test.Html.Event as Event
import Test.Html.Query as Query
import Test.Html.Selector as Selector


type Tab
    = One
    | Two
    | Three


type Msg
    = Select Tab
    | Loom (Effect Msg)


key : Tab -> String
key tab =
    case tab of
        One ->
            "one"

        Two ->
            "two"

        Three ->
            "three"


base : Tab -> Tabs.Config Tab Msg
base current =
    Tabs.config
        { id = "t"
        , name = Label "Settings"
        , items = [ One, Two, Three ]
        , toKey = key
        , selected = current
        , onSelect = Select
        , toMsg = Loom
        }


view : Tabs.Config Tab Msg -> Html Msg
view tabs =
    Html.div (Tabs.root tabs)
        [ Html.div (Tabs.list tabs)
            (List.map (\tab -> Html.button (Tabs.trigger tabs tab) [ Html.text (key tab) ]) [ One, Two, Three ])
        , Html.div [] (List.map (\tab -> Html.div (Tabs.panel tabs tab) []) [ One, Two, Three ])
        ]


trigger : Tab -> Tabs.Config Tab Msg -> Query.Single Msg
trigger tab tabs =
    view tabs |> Query.fromHtml |> Query.find [ Selector.id ("t-trigger-" ++ key tab) ]


panel : Tab -> Tabs.Config Tab Msg -> Query.Single Msg
panel tab tabs =
    view tabs |> Query.fromHtml |> Query.find [ Selector.id ("t-panel-" ++ key tab) ]


press : String -> Query.Single Msg -> Event.Event Msg
press keyName =
    Event.simulate (Event.custom "keydown" (Encode.object [ ( "key", Encode.string keyName ) ]))


{-| What a key press asks for: the tabs it selects and the ids it focuses.
-}
outcome : Event.Event Msg -> Result String { selects : List Tab, focuses : List String }
outcome event =
    Event.toResult event
        |> Result.map
            (\msg ->
                case msg of
                    Select tab ->
                        { selects = [ tab ], focuses = [] }

                    Loom effect ->
                        let
                            parts =
                                Effect.inspect effect
                        in
                        { selects = List.filterMap selected parts.dispatch, focuses = parts.focus }
            )


selected : Msg -> Maybe Tab
selected msg =
    case msg of
        Select tab ->
            Just tab

        Loom _ ->
            Nothing


expectMove : Tab -> Event.Event Msg -> Expect.Expectation
expectMove tab event =
    outcome event |> Expect.equal (Ok { selects = [ tab ], focuses = [ "t-trigger-" ++ key tab ] })


expectFocusOnly : Tab -> Event.Event Msg -> Expect.Expectation
expectFocusOnly tab event =
    outcome event |> Expect.equal (Ok { selects = [], focuses = [ "t-trigger-" ++ key tab ] })


expectIgnored : Event.Event Msg -> Expect.Expectation
expectIgnored event =
    case Event.toResult event of
        Ok _ ->
            Expect.fail "expected the key to be ignored"

        Err _ ->
            Expect.pass


suite : Test
suite =
    describe "Loom.Tabs"
        [ describe "ARIA"
            [ test "list is a named tablist" <|
                \_ ->
                    view (base One)
                        |> Query.fromHtml
                        |> Query.find [ Selector.attribute (Attr.attribute "role" "tablist") ]
                        |> Query.has
                            [ Selector.attribute (Attr.attribute "aria-label" "Settings")
                            , Selector.attribute (Attr.attribute "aria-orientation" "horizontal")
                            ]
            , test "parts emit data-scope, data-part, and data-orientation" <|
                \_ ->
                    let
                        rendered =
                            view (base One |> Tabs.withOrientation Tabs.Vertical)
                                |> Query.fromHtml
                    in
                    Expect.all
                        [ \_ ->
                            rendered
                                |> Query.has
                                    [ Selector.attribute (Attr.attribute "data-scope" "tabs")
                                    , Selector.attribute (Attr.attribute "data-part" "root")
                                    , Selector.attribute (Attr.attribute "data-orientation" "vertical")
                                    ]
                        , \_ ->
                            rendered
                                |> Query.find [ Selector.attribute (Attr.attribute "data-part" "list") ]
                                |> Query.has
                                    [ Selector.attribute (Attr.attribute "data-scope" "tabs")
                                    , Selector.attribute (Attr.attribute "data-orientation" "vertical")
                                    ]
                        , \_ ->
                            rendered
                                |> Query.find [ Selector.id "t-trigger-one" ]
                                |> Query.has
                                    [ Selector.attribute (Attr.attribute "data-scope" "tabs")
                                    , Selector.attribute (Attr.attribute "data-part" "trigger")
                                    , Selector.attribute (Attr.attribute "data-orientation" "vertical")
                                    ]
                        , \_ ->
                            rendered
                                |> Query.find [ Selector.id "t-panel-one" ]
                                |> Query.has
                                    [ Selector.attribute (Attr.attribute "data-scope" "tabs")
                                    , Selector.attribute (Attr.attribute "data-part" "panel")
                                    , Selector.attribute (Attr.attribute "data-orientation" "vertical")
                                    ]
                        ]
                        ()
            , test "selected trigger is the only one in the tab sequence" <|
                \_ ->
                    Expect.all
                        [ \tabs ->
                            trigger One tabs
                                |> Query.has
                                    [ Selector.attribute (Attr.attribute "role" "tab")
                                    , Selector.attribute (Attr.attribute "aria-selected" "true")
                                    , Selector.attribute (Attr.tabindex 0)
                                    , Selector.attribute (Attr.attribute "data-selected" "")
                                    ]
                        , \tabs ->
                            trigger Two tabs
                                |> Query.has
                                    [ Selector.attribute (Attr.attribute "aria-selected" "false")
                                    , Selector.attribute (Attr.tabindex -1)
                                    ]
                        ]
                        (base One)
            , test "trigger and panel reference each other" <|
                \_ ->
                    Expect.all
                        [ \tabs -> trigger Two tabs |> Query.has [ Selector.attribute (Attr.attribute "aria-controls" "t-panel-two") ]
                        , \tabs ->
                            panel Two tabs
                                |> Query.has
                                    [ Selector.attribute (Attr.attribute "role" "tabpanel")
                                    , Selector.attribute (Attr.attribute "aria-labelledby" "t-trigger-two")
                                    ]
                        ]
                        (base One)
            , test "only the selected panel is visible" <|
                \_ ->
                    Expect.all
                        [ \tabs -> panel One tabs |> Query.has [ Selector.attribute (Attr.hidden False) ]
                        , \tabs -> panel Two tabs |> Query.has [ Selector.attribute (Attr.hidden True) ]
                        ]
                        (base One)
            , test "disabled selected tab hands the tab stop to the first enabled tab" <|
                \_ ->
                    base One
                        |> Tabs.withDisabled ((==) One)
                        |> trigger Two
                        |> Query.has
                            [ Selector.attribute (Attr.tabindex 0)
                            ]
            ]
        , describe "keyboard, automatic activation"
            [ test "ArrowRight selects and focuses the next tab" <|
                \_ -> base One |> trigger One |> press "ArrowRight" |> expectMove Two
            , test "ArrowRight wraps from last to first" <|
                \_ -> base Three |> trigger Three |> press "ArrowRight" |> expectMove One
            , test "ArrowLeft wraps from first to last" <|
                \_ -> base One |> trigger One |> press "ArrowLeft" |> expectMove Three
            , test "Home and End jump to the ends" <|
                \_ ->
                    Expect.all
                        [ \tabs -> trigger Two tabs |> press "Home" |> expectMove One
                        , \tabs -> trigger Two tabs |> press "End" |> expectMove Three
                        ]
                        (base Two)
            , test "disabled tabs are skipped" <|
                \_ ->
                    base One
                        |> Tabs.withDisabled ((==) Two)
                        |> trigger One
                        |> press "ArrowRight"
                        |> expectMove Three
            , test "arrows are ignored when every tab is disabled" <|
                \_ ->
                    base One
                        |> Tabs.withDisabled (always True)
                        |> trigger One
                        |> press "ArrowRight"
                        |> expectIgnored
            , test "vertical tabs use Up/Down and ignore Left/Right" <|
                \_ ->
                    Expect.all
                        [ \tabs -> trigger One tabs |> press "ArrowDown" |> expectMove Two
                        , \tabs -> trigger One tabs |> press "ArrowRight" |> expectIgnored
                        ]
                        (base One |> Tabs.withOrientation Tabs.Vertical)
            , test "RTL swaps Left and Right" <|
                \_ ->
                    base One
                        |> Tabs.withDirection Tabs.Rtl
                        |> trigger One
                        |> press "ArrowLeft"
                        |> expectMove Two
            , test "modified keys are left to the browser" <|
                \_ ->
                    base One
                        |> trigger One
                        |> Event.simulate
                            (Event.custom "keydown"
                                (Encode.object [ ( "key", Encode.string "ArrowRight" ), ( "altKey", Encode.bool True ) ])
                            )
                        |> expectIgnored
            ]
        , describe "keyboard, manual activation"
            [ test "arrows move focus without selecting" <|
                \_ ->
                    base One
                        |> Tabs.withActivation Tabs.Manual
                        |> trigger One
                        |> press "ArrowRight"
                        |> expectFocusOnly Two
            , test "Enter and Space select the focused tab" <|
                \_ ->
                    Expect.all
                        [ \tabs -> trigger Two tabs |> press "Enter" |> Event.expect (Select Two)
                        , \tabs -> trigger Two tabs |> press " " |> Event.expect (Select Two)
                        ]
                        (base One |> Tabs.withActivation Tabs.Manual)
            ]
        , describe "pointer"
            [ test "click selects" <|
                \_ -> base One |> trigger Two |> Event.simulate Event.click |> Event.expect (Select Two)
            , test "disabled tabs ignore clicks" <|
                \_ ->
                    base One
                        |> Tabs.withDisabled ((==) Two)
                        |> trigger Two
                        |> Event.simulate Event.click
                        |> expectIgnored
            ]
        ]
