module Loom.Tabs exposing
    ( Config, config
    , Orientation(..), withOrientation
    , Activation(..), withActivation
    , Direction(..), withDirection
    , withDisabled
    , root, list, trigger, panel
    , triggerId, panelId
    )

{-| Tabs, following the [WAI-ARIA tabs pattern](https://www.w3.org/WAI/ARIA/apg/patterns/tabs/).

The functions below return attributes only; you choose the elements. Use a
`button` for triggers.

    tabs =
        Tabs.config
            { id = "settings"
            , name = Label "Settings"
            , items = [ Account, Password ]
            , toKey = tabKey
            , selected = model.tab
            , onSelect = SelectTab
            , toMsg = Loom
            }

    Html.div (Tabs.root tabs)
        [ Html.div (Tabs.list tabs)
            [ Html.button (Tabs.trigger tabs Account) [ Html.text "Account" ]
            , Html.button (Tabs.trigger tabs Password) [ Html.text "Password" ]
            ]
        , Html.div (Tabs.panel tabs Account) [ accountForm ]
        , Html.div (Tabs.panel tabs Password) [ passwordForm ]
        ]

Data attributes: `data-orientation` on every part, `data-selected` on the
selected trigger and panel, `data-disabled` on disabled triggers.


# Config

@docs Config, config
@docs Orientation, withOrientation
@docs Activation, withActivation
@docs Direction, withDirection
@docs withDisabled


# Parts

@docs root, list, trigger, panel


# Ids

@docs triggerId, panelId

-}

import Html exposing (Attribute)
import Html.Attributes as Attr
import Html.Events as Events
import Loom.Effect as Effect exposing (Effect)
import Loom.Internal.Attr as A
import Loom.Internal.Keyboard as Keyboard
import Loom.Name exposing (Name)


{-| -}
type Config value msg
    = Config (Settings value msg)


type alias Settings value msg =
    { id : String
    , name : Name
    , items : List value
    , toKey : value -> String
    , selected : value
    , onSelect : value -> msg
    , toMsg : Effect msg -> msg
    , orientation : Orientation
    , activation : Activation
    , direction : Direction
    , isDisabled : value -> Bool
    }


{-| `id` must be unique on the page; part ids are derived from it and from
`toKey`. `items` lists every tab in visual order.
-}
config :
    { id : String
    , name : Name
    , items : List value
    , toKey : value -> String
    , selected : value
    , onSelect : value -> msg
    , toMsg : Effect msg -> msg
    }
    -> Config value msg
config required =
    Config
        { id = required.id
        , name = required.name
        , items = required.items
        , toKey = required.toKey
        , selected = required.selected
        , onSelect = required.onSelect
        , toMsg = required.toMsg
        , orientation = Horizontal
        , activation = Automatic
        , direction = Ltr
        , isDisabled = \_ -> False
        }


{-| -}
type Orientation
    = Horizontal
    | Vertical


{-| Default: `Horizontal`. Horizontal tabs use Left/Right arrows, vertical
tabs use Up/Down.
-}
withOrientation : Orientation -> Config value msg -> Config value msg
withOrientation orientation (Config s) =
    Config { s | orientation = orientation }


{-| `Automatic` selects a tab as soon as it receives focus. `Manual` moves focus
with the arrows and selects on Enter, Space or click; use it when showing a
panel is slow.
-}
type Activation
    = Automatic
    | Manual


{-| Default: `Automatic`.
-}
withActivation : Activation -> Config value msg -> Config value msg
withActivation activation (Config s) =
    Config { s | activation = activation }


{-| -}
type Direction
    = Ltr
    | Rtl


{-| Default: `Ltr`. In `Rtl`, Left/Right arrows are swapped for horizontal tabs.
-}
withDirection : Direction -> Config value msg -> Config value msg
withDirection direction (Config s) =
    Config { s | direction = direction }


{-| Disabled tabs are skipped by arrow keys and ignore clicks.
-}
withDisabled : (value -> Bool) -> Config value msg -> Config value msg
withDisabled isDisabled (Config s) =
    Config { s | isDisabled = isDisabled }



-- PARTS


{-| -}
root : Config value msg -> List (Attribute msg)
root (Config s) =
    A.part "tabs" "root" ++ [ orientationData s ]


{-| -}
list : Config value msg -> List (Attribute msg)
list (Config s) =
    A.part "tabs" "list"
        ++ [ A.role "tablist"
           , A.name s.name
           , A.aria "orientation" (orientationString s.orientation)
           , orientationData s
           ]


{-| -}
trigger : Config value msg -> value -> List (Attribute msg)
trigger (Config s) value =
    let
        isSelected =
            value == s.selected

        isDisabled =
            s.isDisabled value
    in
    A.part "tabs" "trigger"
        ++ [ Attr.id (triggerIdFor s value)
           , A.role "tab"
           , Attr.type_ "button"
           , A.ariaBool "selected" isSelected
           , A.aria "controls" (panelIdFor s value)
           , Attr.tabindex
                (if Just value == tabbable s then
                    0

                 else
                    -1
                )
           , orientationData s
           ]
        ++ A.dataFlag "selected" isSelected
        ++ A.dataFlag "disabled" isDisabled
        ++ A.when isDisabled [ A.ariaBool "disabled" True ]
        ++ A.when (not isDisabled)
            [ Events.onClick (s.onSelect value)
            , Keyboard.onKeyDown (keyToMsg s value)
            ]


{-| Unselected panels are `hidden`. Panels are focusable so keyboard users can
reach their content even when it has no focusable elements.
-}
panel : Config value msg -> value -> List (Attribute msg)
panel (Config s) value =
    let
        isSelected =
            value == s.selected
    in
    A.part "tabs" "panel"
        ++ [ Attr.id (panelIdFor s value)
           , A.role "tabpanel"
           , A.aria "labelledby" (triggerIdFor s value)
           , Attr.tabindex 0
           , Attr.hidden (not isSelected)
           , orientationData s
           ]
        ++ A.dataFlag "selected" isSelected



-- IDS


{-| -}
triggerId : Config value msg -> value -> String
triggerId (Config s) =
    triggerIdFor s


{-| -}
panelId : Config value msg -> value -> String
panelId (Config s) =
    panelIdFor s


triggerIdFor : Settings value msg -> value -> String
triggerIdFor s value =
    A.id [ s.id, "trigger", s.toKey value ]


panelIdFor : Settings value msg -> value -> String
panelIdFor s value =
    A.id [ s.id, "panel", s.toKey value ]



-- KEYBOARD


keyToMsg : Settings value msg -> value -> String -> Maybe msg
keyToMsg s current key =
    case navigationTarget s current key of
        Just target ->
            Just (s.toMsg (moveTo s target))

        Nothing ->
            if (key == "Enter" || key == " ") && s.activation == Manual then
                Just (s.onSelect current)

            else
                Nothing


moveTo : Settings value msg -> value -> Effect msg
moveTo s target =
    case s.activation of
        Automatic ->
            Effect.batch [ Effect.dispatch (s.onSelect target), Effect.focus (triggerIdFor s target) ]

        Manual ->
            Effect.focus (triggerIdFor s target)


navigationTarget : Settings value msg -> value -> String -> Maybe value
navigationTarget s current key =
    let
        enabled =
            List.filter (not << s.isDisabled) s.items

        ( previousKey, nextKey ) =
            case ( s.orientation, s.direction ) of
                ( Vertical, _ ) ->
                    ( "ArrowUp", "ArrowDown" )

                ( Horizontal, Ltr ) ->
                    ( "ArrowLeft", "ArrowRight" )

                ( Horizontal, Rtl ) ->
                    ( "ArrowRight", "ArrowLeft" )
    in
    if key == nextKey then
        step 1 current enabled

    else if key == previousKey then
        step (negate 1) current enabled

    else if key == "Home" then
        List.head enabled

    else if key == "End" then
        List.head (List.reverse enabled)

    else
        Nothing


step : Int -> value -> List value -> Maybe value
step delta current values =
    let
        count =
            List.length values
    in
    if count == 0 then
        Nothing

    else
        indexOf current values
            |> Maybe.andThen (\index -> List.head (List.drop (modBy count (index + delta)) values))


indexOf : value -> List value -> Maybe Int
indexOf target values =
    values
        |> List.indexedMap Tuple.pair
        |> List.filter (\( _, value ) -> value == target)
        |> List.head
        |> Maybe.map Tuple.first


{-| The one trigger in the tab sequence: the selected tab, or the first enabled
tab when the selected one is disabled or missing.
-}
tabbable : Settings value msg -> Maybe value
tabbable s =
    if List.member s.selected s.items && not (s.isDisabled s.selected) then
        Just s.selected

    else
        List.head (List.filter (not << s.isDisabled) s.items)



-- HELPERS


orientationData : Settings value msg -> Attribute msg
orientationData s =
    A.dataValue "orientation" (orientationString s.orientation)


orientationString : Orientation -> String
orientationString orientation =
    case orientation of
        Horizontal ->
            "horizontal"

        Vertical ->
            "vertical"
