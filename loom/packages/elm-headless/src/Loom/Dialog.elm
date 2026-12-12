module Loom.Dialog exposing
    ( Config, config
    , withLightDismiss, withDescription, withOnClose
    , trigger, popup, title, description, close
    , titleId, descriptionId
    )

{-| **Experimental.** A modal dialog built on the native `<dialog>` element and
invoker commands, so it opens and closes without JavaScript. The browser
makes the rest of the page inert, traps focus, closes on Escape and returns
focus to the trigger.

    dialog =
        Dialog.config { id = "delete" }

    Html.div []
        [ Html.button (Dialog.trigger dialog) [ Html.text "Delete…" ]
        , Html.node "dialog"
            (Dialog.popup dialog)
            [ Html.h2 (Dialog.title dialog) [ Html.text "Delete project?" ]
            , Html.button (Dialog.close dialog) [ Html.text "Cancel" ]
            ]
        ]

`popup` must be applied to a `dialog` element, and `title` must be rendered
inside it: the dialog's accessible name comes from the title.

@docs Config, config
@docs withLightDismiss, withDescription, withOnClose
@docs trigger, popup, title, description, close
@docs titleId, descriptionId

-}

import Html exposing (Attribute)
import Html.Attributes as Attr
import Html.Events as Events
import Json.Decode as Decode
import Loom.Internal.Attr as A


{-| -}
type Config msg
    = Config
        { id : String
        , lightDismiss : Bool
        , hasDescription : Bool
        , onClose : Maybe msg
        }


{-| -}
config : { id : String } -> Config msg
config { id } =
    Config { id = id, lightDismiss = False, hasDescription = False, onClose = Nothing }


{-| Also close when clicking the backdrop (`closedby="any"`).
-}
withLightDismiss : Config msg -> Config msg
withLightDismiss (Config c) =
    Config { c | lightDismiss = True }


{-| Declare that `description` is rendered, so the dialog references it with
`aria-describedby`.
-}
withDescription : Config msg -> Config msg
withDescription (Config c) =
    Config { c | hasDescription = True }


{-| -}
withOnClose : msg -> Config msg -> Config msg
withOnClose onClose (Config c) =
    Config { c | onClose = Just onClose }


{-| Apply to a `button`.
-}
trigger : Config msg -> List (Attribute msg)
trigger (Config c) =
    A.part "dialog" "trigger"
        ++ [ Attr.type_ "button"
           , A.aria "haspopup" "dialog"
           , Attr.attribute "commandfor" (rootId c.id)
           , Attr.attribute "command" "show-modal"
           ]


{-| Apply to a `dialog` element.
-}
popup : Config msg -> List (Attribute msg)
popup (Config c) =
    A.part "dialog" "popup"
        ++ [ Attr.id (rootId c.id)
           , A.ariaBool "modal" True
           , A.aria "labelledby" (titleId c.id)
           ]
        ++ A.when c.hasDescription [ A.aria "describedby" (descriptionId c.id) ]
        ++ A.when c.lightDismiss [ Attr.attribute "closedby" "any" ]
        ++ (case c.onClose of
                Just onClose ->
                    [ Events.on "close" (Decode.succeed onClose) ]

                Nothing ->
                    []
           )


{-| -}
title : Config msg -> List (Attribute msg)
title (Config c) =
    A.part "dialog" "title" ++ [ Attr.id (titleId c.id) ]


{-| -}
description : Config msg -> List (Attribute msg)
description (Config c) =
    A.part "dialog" "description" ++ [ Attr.id (descriptionId c.id) ]


{-| Apply to a `button` inside the dialog.
-}
close : Config msg -> List (Attribute msg)
close (Config c) =
    A.part "dialog" "close"
        ++ [ Attr.type_ "button"
           , Attr.attribute "commandfor" (rootId c.id)
           , Attr.attribute "command" "close"
           ]


{-| -}
titleId : String -> String
titleId id =
    A.id [ id, "title" ]


{-| -}
descriptionId : String -> String
descriptionId id =
    A.id [ id, "description" ]


rootId : String -> String
rootId id =
    A.id [ id ]
