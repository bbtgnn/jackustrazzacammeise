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
| 02-local-table-module | done | `da7a3f1` | `.scratch/app-fsm/02-local-table-module/PLAN.md` | landed |
| 03-online-table-module | done | `9588b69` | `.scratch/app-fsm/03-online-table-module/PLAN.md` | landed |
| 04-main-thin-views | done | `5056480` | `.scratch/app-fsm/04-main-thin-views/PLAN.md` | landed |
| 05-peer-thin | open | — | — | next after 04 |
| 06-match-internal-fsm | open | — | — | after 05 preferred |

## Landed

- **01-app-fsm** — `7e112e3` (2026-12-12): `src/App.elm` + Main wire; 174 tests. Via [Tier-2 01-app-fsm](d0e5ee9c-ce2b-4f19-bf29-000b708cf0d8).
- **02-local-table-module** — `da7a3f1` (2026-12-12): `Local.Table` begin/update + Effects; Main forwards local play; 187 tests; tip re-verified. Via [Tier-2 02-local-table](697cb614-a8cb-4be3-9912-e0f081d21155).
- **03-online-table-module** — `9588b69` (2026-12-12): `Online.HostTable` / `Online.GuestTable` begin/update + Effects; Main maps Broadcast/EmitAct; 204 tests. Via tier-2.
- **04-main-thin-views** — `5056480` (2026-12-12): `View.Setup` / `View.Table` / `View.GuestTable` / `View.Over` / `View.Shared`; Main 4030→2422 LOC; 204 tests · build green. Not pushed.

## Decisions

- **2026-12-12** — Interview: grain FSM→splits; no Lobby; App + Views; tracker `.scratch/app-fsm/`; baseline `ef37b66`; no stop after 01; 05 peer-thin + 06 Match FSM in round.
- **2026-12-12** — Pattern: `Online.Connection` + elm-state-machines phantoms.
- **2026-12-12** — Table play: Local/Host Match | Guest Snapshot.
- **2026-12-12** — **agent-decided** (01): `AppFsm` tests; Guest Over prefers `App.snapshot`; nits deferred.
- **2026-12-12** — 02 before 03 (Main overlap).
- **2026-12-12** — **agent-decided** (02): new `Local/Table.elm`; Match in/out + State/Effect; Main owns Subs; PauseMenu/Focus nits deferred.
- **2026-12-12** — **agent-decided** (03): new `Online/HostTable.elm` + `Online/GuestTable.elm` (not deepen Host/Guest); Broadcast/EmitAct Effects; Host afterMatch Host-only; SetAuto→Broadcast mirror DoAuto; views → 04; seq/rematch nits deferred.

## Open questions

_(none)_
