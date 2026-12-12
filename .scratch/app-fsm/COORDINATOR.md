# Coordinator ledger — App FSM + Main split

- **Goal:** Encode outer app lifecycle with `the-sett/elm-state-machines` (game always present at Table), deepen Main via real seams, then thin PeerRoom and Match-internal FSM.
- **Working branch:** `coord/elm-rebuild`
- **Baseline:** `ef37b66`
- **Tracker:** `.scratch/app-fsm/issues/`
- **Checks:** `npm test` · `npm run build`
- **Opened:** 2026-12-12
- **$each:** plan → implement → review → fix → commit
- **$repeat:** 1
- **Stop points:** none (user: do not stop after 01)
- **Constraint:** no merge to `main`; Pages stays JS on `main`; Elm local only

## Items

| item | status | commits | plan | notes |
|------|--------|---------|------|-------|
| 01-app-fsm | done | `7e112e3` | `.scratch/app-fsm/01-app-fsm/PLAN.md` | landed |
| 02-local-table-module | done | `99ffc61` | `.scratch/app-fsm/02-local-table-module/PLAN.md` | landed |
| 03-online-table-module | open | — | — | wait for 02 (Main overlap) |
| 04-main-thin-views | open | — | — | blocked by 02+03 |
| 05-peer-thin | open | — | — | blocked by 04 |
| 06-match-internal-fsm | open | — | — | after 05 preferred |

## Landed

- **01-app-fsm** — `7e112e3` (2026-12-12): `src/App.elm` + Main wire; Table Local|Host Match | Guest Snapshot; 174 tests; build green; browser smoke OK. Via [Tier-2 01-app-fsm](d0e5ee9c-ce2b-4f19-bf29-000b708cf0d8). Tip re-verified 174 + build.
- **02-local-table-module** — `99ffc61` (2026-12-12): `Local.Table` begin/update + Effects; Main forwards local play; 187 tests; build green.

## Decisions

- **2026-12-12** — Interview: grain FSM→splits; no Lobby state (create/join in Setup); `App.elm` + View modules; tracker `.scratch/app-fsm/`; baseline `ef37b66`; **no stop after 01**; include **05 peer-thin** and **06 Match internal FSM** in this round (user `/coordinate`).
- **2026-12-12** — Pattern: mirror `Online.Connection` + package example (`State` / `Allowed` phantoms). Package already in `elm.json`.
- **2026-12-12** — Table play payload: Local/Host = `Match.Match`; Guest = `Protocol.Snapshot`.
- **2026-12-12** — **agent-decided** (01): test module `AppFsm`; Event/step helpers; Guest Over prefers `App.snapshot`; nits deferred.
- **2026-12-12** — Dispatch 02 before 03 (shared `Main.elm`).

## Open questions

_(none)_
