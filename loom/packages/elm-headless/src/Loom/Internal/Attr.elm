module Loom.Internal.Attr exposing
    ( aria
    , ariaBool
    , dataFlag
    , dataValue
    , id
    , name
    , part
    , role
    , when
    )

import Html exposing (Attribute)
import Html.Attributes as Attr
import Loom.Name exposing (Name(..))


part : String -> String -> List (Attribute msg)
part scope partName =
    [ Attr.attribute "data-scope" scope
    , Attr.attribute "data-part" partName
    ]


role : String -> Attribute msg
role =
    Attr.attribute "role"


aria : String -> String -> Attribute msg
aria key value =
    Attr.attribute ("aria-" ++ key) value


ariaBool : String -> Bool -> Attribute msg
ariaBool key value =
    aria key
        (if value then
            "true"

         else
            "false"
        )


{-| Presence attribute such as `data-selected`, rendered only when `True`.
-}
dataFlag : String -> Bool -> List (Attribute msg)
dataFlag key on =
    when on [ Attr.attribute ("data-" ++ key) "" ]


dataValue : String -> String -> Attribute msg
dataValue key value =
    Attr.attribute ("data-" ++ key) value


name : Name -> Attribute msg
name accessibleName =
    case accessibleName of
        Label text ->
            aria "label" text

        LabelledBy target ->
            aria "labelledby" target


when : Bool -> List (Attribute msg) -> List (Attribute msg)
when condition attrs =
    if condition then
        attrs

    else
        []


{-| Ids derived from user keys; characters that are awkward in ids or CSS
selectors are replaced so derived ids stay valid.
-}
id : List String -> String
id segments =
    segments
        |> List.map (String.map sanitize)
        |> String.join "-"


sanitize : Char -> Char
sanitize char =
    if Char.isAlphaNum char || char == '-' || char == '_' then
        char

    else
        '_'
