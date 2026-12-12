module Loom.Name exposing (Name(..))

{-| Accessible names for components that take a `Name` in config (currently
`Loom.Tabs` for the tab list). Dialogs name themselves by rendering a visible
`title` part; they do not use this type.

@docs Name

-}


{-| `Label` is announced verbatim (`aria-label`). `LabelledBy` points at the id
of a visible element whose text is the name (`aria-labelledby`); prefer it when
a visible label exists.
-}
type Name
    = Label String
    | LabelledBy String
