module Loom.Popover exposing
    ( Config, config
    , Mode(..), withMode
    , Invoker(..), withInvoker
    , withOnToggle
    , trigger, popup
    )

{-| **Experimental.** A popover built on the native
[Popover API](https://developer.mozilla.org/en-US/docs/Web/API/Popover_API):
the browser renders it in the top layer, closes it on Escape and outside
clicks, and exposes the expanded state of the trigger to assistive technology.
Elm holds no open/closed state; listen with `withOnToggle` if you need it.

    popover =
        Popover.config { id = "filters" }

    Html.div []
        [ Html.button (Popover.trigger popover) [ Html.text "Filters" ]
        , Html.div (Popover.popup popover) [ filtersForm ]
        ]

Style the open popup with the `open` condition (`:popover-open`).

@docs Config, config
@docs Mode, withMode
@docs Invoker, withInvoker
@docs withOnToggle
@docs trigger, popup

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
        , mode : Mode
        , invoker : Invoker
        , onToggle : Maybe (Bool -> msg)
        }


{-| -}
config : { id : String } -> Config msg
config { id } =
    Config { id = id, mode = Auto, invoker = PopoverTarget, onToggle = Nothing }


{-| `Auto` closes on Escape, outside click, and when another auto popover
opens. `Manual` only closes from its trigger.
-}
type Mode
    = Auto
    | Manual


{-| Default: `Auto`.
-}
withMode : Mode -> Config msg -> Config msg
withMode mode (Config c) =
    Config { c | mode = mode }


{-| How the trigger is wired to the popup: `popovertarget` (widest support) or
an invoker command (`commandfor` + `command="toggle-popover"`).
-}
type Invoker
    = PopoverTarget
    | Command


{-| Default: `PopoverTarget`.
-}
withInvoker : Invoker -> Config msg -> Config msg
withInvoker invoker (Config c) =
    Config { c | invoker = invoker }


{-| Called with `True` when the popup opens and `False` when it closes.
-}
withOnToggle : (Bool -> msg) -> Config msg -> Config msg
withOnToggle onToggle (Config c) =
    Config { c | onToggle = Just onToggle }


{-| Apply to a `button`.
-}
trigger : Config msg -> List (Attribute msg)
trigger (Config c) =
    A.part "popover" "trigger"
        ++ Attr.type_ "button"
        :: (case c.invoker of
                PopoverTarget ->
                    [ Attr.attribute "popovertarget" (rootId c.id) ]

                Command ->
                    [ Attr.attribute "commandfor" (rootId c.id)
                    , Attr.attribute "command" "toggle-popover"
                    ]
           )


{-| -}
popup : Config msg -> List (Attribute msg)
popup (Config c) =
    A.part "popover" "popup"
        ++ [ Attr.id (rootId c.id)
           , Attr.attribute "popover"
                (case c.mode of
                    Auto ->
                        "auto"

                    Manual ->
                        "manual"
                )
           ]
        ++ (case c.onToggle of
                Just onToggle ->
                    [ Events.on "toggle"
                        (Decode.field "newState" Decode.string
                            |> Decode.map (\state -> onToggle (state == "open"))
                        )
                    ]

                Nothing ->
                    []
           )


rootId : String -> String
rootId id =
    A.id [ id ]
