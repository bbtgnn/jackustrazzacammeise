# 04 — Thin Main + View modules

## Done means

- `Main.elm` is Browser.element wiring: init/update/view/subscriptions dispatching to App FSM + Local/Online table modules.
- Views live in dedicated modules (`View/Setup`, `View/Table`, `View/Over` or equivalent) taking typed state — not a shallow `MainView` dump of the old mega-model.
- Line count in `Main.elm` drops substantially; behaviour unchanged.
- `npm test` · `npm run build` green; browser smoke Setup + local Table.

## Acceptance

- [x] Setup / Table / Over Html extracted behind small view interfaces
- [x] `Main.elm` no longer owns the bulk of markup
- [x] UI smoke: setup screen, start local Match, see table
- [x] Checks green

## Blocked by

02-local-table-module, 03-online-table-module
