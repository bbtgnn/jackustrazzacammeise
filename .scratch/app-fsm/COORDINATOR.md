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
| 03-online-table-module | done | `82ca1ef` | `.scratch/app-fsm/03-online-table-module/PLAN.md` | landed |
| 04-main-thin-views | done | `b961d54` | `.scratch/app-fsm/04-main-thin-views/PLAN.md` | Main 4030→2422 |
| 05-peer-thin | done | `721513d` | `.scratch/app-fsm/05-peer-thin/PLAN.md` | peer-room 368→340; policy→Elm; 206 tests |
| 06-match-internal-fsm | open | — | — | after 05 |

## Landed

- **01-app-fsm** — `7e112e3` — Via [Tier-2 01-app-fsm](d0e5ee9c-ce2b-4f19-bf29-000b708cf0d8).
- **02-local-table-module** — `da7a3f1` — Via [Tier-2 02-local-table](697cb614-a8cb-4be3-9912-e0f081d21155).
- **03-online-table-module** — `82ca1ef` — Via [Tier-2 03-online-table](138dcc64-b635-48f5-ae43-eb58ee3e3ad2).
- **04-main-thin-views** — `b961d54` (2026-12-12): View.{Setup,Table,GuestTable,Over,Shared}; Main 4030→2422; 204 tests; browser smoke OK. Via [Tier-2 04-thin-views](39a5fb84-4d00-42d1-98e3-3b66b69a2535). Tip re-verified.
- **05-peer-thin** — `721513d` (2026-12-12): PeerRoom transport-only; presence/Hi/closed-leave/host-gone debounce→Elm; 368→340 LOC; 206 tests · build green. Not pushed.

## Decisions

- **2026-12-12** — Interview locked; no stop after 01; 05+06 in round.
- **2026-12-12** — **agent-decided** (04): five View modules (Guest separate); Config msg not Model dump; skip view TDD; ≤2200 stretch missed (~2422).
- **2026-12-12** — **agent-decided** (05 plan): PeerRoom transport-only; JS→Elm = presence + Guest Hi + Host closed-leave + host-gone debounce; peerCmd/Sub byte-stable (JS drops `host-gone` emit); ≤~280 LOC; no audio-port fatten.

## Open questions

_(none)_
