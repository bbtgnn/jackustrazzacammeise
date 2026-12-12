# elm-state-machines for Screen

**Status:** accepted

The outer UI lifecycle (Setup ⇄ Lobby → Table → Over) is modeled with [the-sett/elm-state-machines](https://package.elm-lang.org/packages/the-sett/elm-state-machines/latest/) phantom tags on `App.Screen`. Illegal transitions become type errors instead of runtime guards. Nested page TEA (Lobby, Table Local/Host/Guest, Over) stays ordinary Model/Msg; only the root screen boundary uses the state machine.
