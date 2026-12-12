# 02 — Local table deep module

## Done means

- Extract local Table update/clocks/CPU schedule/FX apply into a deep module (e.g. `Local/Table.elm` or deepen `Local/Session`) that takes the typed Local Table state from the App FSM.
- `Main` only forwards Msgs / Cmds at the seam; local Match rules stay in `Domain.Match`.
- `npm test` · `npm run build` green.

## Acceptance

- [x] Local Table play logic lives behind a small interface (init/update/subs or equivalent)
- [x] Callers do not re-`Maybe` Match for local Table
- [x] Tests for the module seam (or extended LocalSession/LocalFx)
- [x] Checks green

## Blocked by

01-app-fsm
