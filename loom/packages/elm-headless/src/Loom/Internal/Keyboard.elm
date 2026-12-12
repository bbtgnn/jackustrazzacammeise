module Loom.Internal.Keyboard exposing (onKeyDown)

import Html exposing (Attribute)
import Html.Events as Events
import Json.Decode as Decode exposing (Decoder)


{-| Handle `keydown` for the keys the function returns a message for; those
keys get `preventDefault`. Keys pressed with Alt, Ctrl or Meta are left to the
browser and assistive technology.
-}
onKeyDown : (String -> Maybe msg) -> Attribute msg
onKeyDown toMsg =
    Events.custom "keydown"
        (Decode.map2 Tuple.pair (Decode.field "key" Decode.string) modified
            |> Decode.andThen
                (\( key, isModified ) ->
                    case ( isModified, toMsg key ) of
                        ( False, Just msg ) ->
                            Decode.succeed { message = msg, stopPropagation = False, preventDefault = True }

                        _ ->
                            Decode.fail "unhandled key"
                )
        )


modified : Decoder Bool
modified =
    Decode.map3 (\alt ctrl meta -> alt || ctrl || meta)
        (flag "altKey")
        (flag "ctrlKey")
        (flag "metaKey")


flag : String -> Decoder Bool
flag field =
    Decode.oneOf [ Decode.field field Decode.bool, Decode.succeed False ]
