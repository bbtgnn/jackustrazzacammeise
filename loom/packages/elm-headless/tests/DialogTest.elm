module DialogTest exposing (suite)

import Expect
import Html
import Html.Attributes as Attr
import Json.Encode as Encode
import Loom.Dialog as Dialog
import Test exposing (Test, describe, test)
import Test.Html.Event as Event
import Test.Html.Query as Query
import Test.Html.Selector as Selector


type Msg
    = Closed


base : Dialog.Config Msg
base =
    Dialog.config { id = "delete" }


view : Dialog.Config Msg -> Html.Html Msg
view dialog =
    Html.div []
        [ Html.button (Dialog.trigger dialog) [ Html.text "Delete…" ]
        , Html.node "dialog"
            (Dialog.popup dialog)
            [ Html.h2 (Dialog.title dialog) [ Html.text "Delete project?" ]
            , Html.p (Dialog.description dialog) [ Html.text "This cannot be undone." ]
            , Html.button (Dialog.close dialog) [ Html.text "Cancel" ]
            ]
        ]


trigger : Dialog.Config Msg -> Query.Single Msg
trigger dialog =
    view dialog
        |> Query.fromHtml
        |> Query.find [ Selector.attribute (Attr.attribute "data-part" "trigger") ]


popup : Dialog.Config Msg -> Query.Single Msg
popup dialog =
    view dialog
        |> Query.fromHtml
        |> Query.find [ Selector.tag "dialog" ]


title : Dialog.Config Msg -> Query.Single Msg
title dialog =
    view dialog
        |> Query.fromHtml
        |> Query.find [ Selector.attribute (Attr.attribute "data-part" "title") ]


description : Dialog.Config Msg -> Query.Single Msg
description dialog =
    view dialog
        |> Query.fromHtml
        |> Query.find [ Selector.attribute (Attr.attribute "data-part" "description") ]


close : Dialog.Config Msg -> Query.Single Msg
close dialog =
    view dialog
        |> Query.fromHtml
        |> Query.find [ Selector.attribute (Attr.attribute "data-part" "close") ]


expectIgnored : Event.Event Msg -> Expect.Expectation
expectIgnored event =
    case Event.toResult event of
        Ok _ ->
            Expect.fail "expected no handler"

        Err _ ->
            Expect.pass


suite : Test
suite =
    describe "Loom.Dialog"
        [ test "trigger uses show-modal command and presence attributes" <|
            \_ ->
                trigger base
                    |> Query.has
                        [ Selector.attribute (Attr.attribute "data-scope" "dialog")
                        , Selector.attribute (Attr.attribute "data-part" "trigger")
                        , Selector.attribute (Attr.type_ "button")
                        , Selector.attribute (Attr.attribute "aria-haspopup" "dialog")
                        , Selector.attribute (Attr.attribute "commandfor" "delete")
                        , Selector.attribute (Attr.attribute "command" "show-modal")
                        ]
        , test "close uses close command" <|
            \_ ->
                close base
                    |> Query.has
                        [ Selector.attribute (Attr.attribute "data-part" "close")
                        , Selector.attribute (Attr.type_ "button")
                        , Selector.attribute (Attr.attribute "commandfor" "delete")
                        , Selector.attribute (Attr.attribute "command" "close")
                        ]
        , test "popup defaults to labelledby, aria-modal, without describedby or closedby" <|
            \_ ->
                Expect.all
                    [ \dialog ->
                        popup dialog
                            |> Query.has
                                [ Selector.attribute (Attr.attribute "data-part" "popup")
                                , Selector.attribute (Attr.id "delete")
                                , Selector.attribute (Attr.attribute "aria-modal" "true")
                                , Selector.attribute (Attr.attribute "aria-labelledby" "delete-title")
                                ]
                    , \dialog ->
                        popup dialog
                            |> Query.hasNot
                                [ Selector.attribute (Attr.attribute "aria-describedby" "delete-description")
                                , Selector.attribute (Attr.attribute "closedby" "any")
                                ]
                    ]
                    base
        , test "withDescription sets aria-describedby" <|
            \_ ->
                base
                    |> Dialog.withDescription
                    |> popup
                    |> Query.has [ Selector.attribute (Attr.attribute "aria-describedby" "delete-description") ]
        , test "withLightDismiss sets closedby=any" <|
            \_ ->
                base
                    |> Dialog.withLightDismiss
                    |> popup
                    |> Query.has [ Selector.attribute (Attr.attribute "closedby" "any") ]
        , test "title and description ids match Dialog helpers" <|
            \_ ->
                Expect.all
                    [ \dialog ->
                        title dialog
                            |> Query.has
                                [ Selector.attribute (Attr.attribute "data-part" "title")
                                , Selector.attribute (Attr.id (Dialog.titleId "delete"))
                                ]
                    , \dialog ->
                        description dialog
                            |> Query.has
                                [ Selector.attribute (Attr.attribute "data-part" "description")
                                , Selector.attribute (Attr.id (Dialog.descriptionId "delete"))
                                ]
                    ]
                    base
        , test "reference integrity with an id that needs sanitizing" <|
            \_ ->
                let
                    rawId =
                        "del ete.1"

                    sanitizedId =
                        "del_ete_1"

                    dialog =
                        Dialog.config { id = rawId }
                            |> Dialog.withDescription

                    rendered =
                        Html.div []
                            [ Html.button (Dialog.trigger dialog) []
                            , Html.node "dialog"
                                (Dialog.popup dialog)
                                [ Html.h2 (Dialog.title dialog) []
                                , Html.p (Dialog.description dialog) []
                                , Html.button (Dialog.close dialog) []
                                ]
                            ]
                            |> Query.fromHtml

                    titleAttrId =
                        Dialog.titleId rawId

                    descriptionAttrId =
                        Dialog.descriptionId rawId
                in
                Expect.all
                    [ \_ ->
                        rendered
                            |> Query.find [ Selector.tag "dialog" ]
                            |> Query.has
                                [ Selector.attribute (Attr.id sanitizedId)
                                , Selector.attribute (Attr.attribute "aria-labelledby" titleAttrId)
                                , Selector.attribute (Attr.attribute "aria-describedby" descriptionAttrId)
                                ]
                    , \_ ->
                        Expect.equal titleAttrId (sanitizedId ++ "-title")
                    , \_ ->
                        Expect.equal descriptionAttrId (sanitizedId ++ "-description")
                    , \_ ->
                        rendered
                            |> Query.find [ Selector.attribute (Attr.attribute "data-part" "title") ]
                            |> Query.has [ Selector.attribute (Attr.id titleAttrId) ]
                    , \_ ->
                        rendered
                            |> Query.find [ Selector.attribute (Attr.attribute "data-part" "description") ]
                            |> Query.has [ Selector.attribute (Attr.id descriptionAttrId) ]
                    , \_ ->
                        rendered
                            |> Query.find [ Selector.attribute (Attr.attribute "data-part" "trigger") ]
                            |> Query.has [ Selector.attribute (Attr.attribute "commandfor" sanitizedId) ]
                    , \_ ->
                        rendered
                            |> Query.find [ Selector.attribute (Attr.attribute "data-part" "close") ]
                            |> Query.has [ Selector.attribute (Attr.attribute "commandfor" sanitizedId) ]
                    ]
                    ()
        , test "without withOnClose a close event produces no message" <|
            \_ ->
                popup base
                    |> Event.simulate (Event.custom "close" (Encode.object []))
                    |> expectIgnored
        , test "withOnClose emits Closed on close" <|
            \_ ->
                base
                    |> Dialog.withOnClose Closed
                    |> popup
                    |> Event.simulate (Event.custom "close" (Encode.object []))
                    |> Event.expect Closed
        ]
