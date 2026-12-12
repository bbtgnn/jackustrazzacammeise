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
| 05-peer-thin | done | `7afaef4` | `.scratch/app-fsm/05-peer-thin/PLAN.md` | peer-room 368→340 |
| 06-match-internal-fsm | done | _(pending SHA)_ | `.scratch/app-fsm/06-match-internal-fsm/PLAN.md` | Mode phantoms A–H; claim/waiting stay Maybe/Bool; 206 tests |

## Landed

- **01** `7e112e3` — [Tier-2 01-app-fsm](d0e5ee9c-ce2b-4f19-bf29-000b708cf0d8)
- **02** `da7a3f1` — [Tier-2 02-local-table](697cb614-a8cb-4be3-9912-e0f081d21155)
- **03** `82ca1ef` — [Tier-2 03-online-table](138dcc64-b635-48f5-ae43-eb58ee3e3ad2)
- **04** `b961d54` — [Tier-2 04-thin-views](39a5fb84-4d00-42d1-98e3-3b66b69a2535) Main 4030→2422
- **05-peer-thin** — `7afaef4` (2026-12-12): PeerRoom transport-only; presence/Hi/closed-leave/host-gone debounce → Elm; 368→340 LOC; 206 tests. Via [Tier-2 05-peer-thin](a4950880-99f2-4000-9100-88f8f75b6690). Tip re-verified.

## Decisions

- **2026-12-12** — Interview locked; 05+06 in round; no stop after 01.
- **2026-12-12** — **agent-decided** (05): four policies→Elm; port stable JS drops host-gone; ≤280 stretch deferred (friction).
- **2026-12-12** — **agent-decided** (06 plan): Match `Mode` phantoms (`Playing|Prompting|Jacking|Timing`) replace phase+jack+timer+prompt soup; public `phase`/`prompt` getters + Match type alias kept; claim/pend/waiting stay Maybe/Bool; deep Match only.

## Friction

- **05** peer-room ≤280 stretch missed (340) — PeerJS join core stays; offer `/retro` at run end if desired.
- Repeated SHA-in-tree amend drift on PLAN/ledger (gitignored) — note for agents: don't amend for tracker SHA.

## Open questions

_(none)_
