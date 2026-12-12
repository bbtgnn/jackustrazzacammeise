module Loom.Button exposing
    ( Config, config
    , withDisabled, withFocusableWhenDisabled
    , withLabel, withSubmit
    , NonNative(..), withNonNative
    , attributes
    )

{-| A button. Prefer rendering a real `button` element; `withNonNative` adds the
role and keyboard handling needed when you must use another element.

    Html.button (Button.attributes (Button.config { onPress = Save })) [ Html.text "Save" ]

Data attributes: `data-disabled` when disabled.

@docs Config, config
@docs withDisabled, withFocusableWhenDisabled
@docs withLabel, withSubmit
@docs NonNative, withNonNative
@docs attributes

-}

import Html exposing (Attribute)
import Html.Attributes as Attr
import Html.Events as Events
import Loom.Internal.Attr as A
import Loom.Internal.Keyboard as Keyboard


{-| -}
type Config msg
    = Config
        { onPress : msg
        , disabled : Bool
        , focusableWhenDisabled : Bool
        , label : Maybe String
        , submit : Bool
        , nonNative : Maybe NonNative
        }


{-| -}
config : { onPress : msg } -> Config msg
config { onPress } =
    Config
        { onPress = onPress
        , disabled = False
        , focusableWhenDisabled = False
        , label = Nothing
        , submit = False
        , nonNative = Nothing
        }


{-| -}
withDisabled : Bool -> Config msg -> Config msg
withDisabled disabled (Config c) =
    Config { c | disabled = disabled }


{-| Keep a disabled button in the tab order (using `aria-disabled` instead of
`disabled`), for buttons that become disabled while focused, such as during
a pending submit.
-}
withFocusableWhenDisabled : Config msg -> Config msg
withFocusableWhenDisabled (Config c) =
    Config { c | focusableWhenDisabled = True }


{-| Accessible name for buttons without visible text, such as icon-only buttons.
-}
withLabel : String -> Config msg -> Config msg
withLabel label (Config c) =
    Config { c | label = Just label }


{-| Render `type="submit"` instead of the default `type="button"`.
-}
withSubmit : Config msg -> Config msg
withSubmit (Config c) =
    Config { c | submit = True }


{-| The element the attributes are applied to, when it is not a `button`.
`Link` keeps the element's own Enter behavior and only adds Space.
-}
type NonNative
    = Generic
    | Link


{-| -}
withNonNative : NonNative -> Config msg -> Config msg
withNonNative nonNative (Config c) =
    Config { c | nonNative = Just nonNative }


{-| -}
attributes : Config msg -> List (Attribute msg)
attributes (Config c) =
    let
        ariaDisabled =
            c.disabled && (c.focusableWhenDisabled || c.nonNative /= Nothing)

        interactive =
            not c.disabled
    in
    A.part "button" "root"
        ++ A.dataFlag "disabled" c.disabled
        ++ (case c.label of
                Just label ->
                    [ A.aria "label" label ]

                Nothing ->
                    []
           )
        ++ (case c.nonNative of
                Nothing ->
                    [ Attr.type_
                        (if c.submit then
                            "submit"

                         else
                            "button"
                        )
                    , Attr.disabled (c.disabled && not c.focusableWhenDisabled)
                    ]

                Just kind ->
                    [ A.role "button"
                    , Attr.tabindex
                        (if c.disabled && not c.focusableWhenDisabled then
                            -1

                         else
                            0
                        )
                    ]
                        ++ A.when interactive (nonNativeKeys kind c.onPress)
           )
        ++ A.when ariaDisabled [ A.ariaBool "disabled" True ]
        ++ A.when interactive [ Events.onClick c.onPress ]


{-| Space activates on keydown rather than keyup as native buttons do: an Elm
handler can only prevent the page from scrolling by producing a message.
-}
nonNativeKeys : NonNative -> msg -> List (Attribute msg)
nonNativeKeys kind onPress =
    let
        activates key =
            key == " " || (key == "Enter" && kind == Generic)
    in
    [ Keyboard.onKeyDown
        (\key ->
            if activates key then
                Just onPress

            else
                Nothing
        )
    ]
