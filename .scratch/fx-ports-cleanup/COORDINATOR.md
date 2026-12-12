# Coordinator ledger — FX / ports cleanup

- **Goal:** Move leftover oracle FX from `public/index.html` into Elm (elm-motion); leave only thin Web Audio / PeerJS / storage ports. Scout: `57808c3c-9ffc-4e91-be01-ad8d4fb8d6e2`.
- **Working branch:** `coord/elm-rebuild`
- **Baseline:** `7584f3b`
- **Tracker:** `.scratch/fx-ports-cleanup/issues/`
- **Checks:** `npm test` · `npm run build`
- **Opened:** 2026-12-12
- **$each:** plan → implement → review → fix → commit
- **$repeat:** 1
- **Stop points:** none (C5 all rec)
- **Constraint:** no merge to `main`; Pages stays JS on `main`

## Items

| item | status | commits | plan | notes |
|------|--------|---------|------|-------|
| 01-shell-split | done | `7ffc2a4` | `.scratch/fx-ports-cleanup/01-shell-split/PLAN.md` | landed |
| 02-reduced-settings | done | `7a0af63` | `.scratch/fx-ports-cleanup/02-reduced-settings/PLAN.md` | landed |
| 03-take-fx-elm | done | `5446c7e` | `.scratch/fx-ports-cleanup/03-take-fx-elm/PLAN.md` | landed; elm-watch DX preserved |
| 04-jackpot-sparks | done | `18e6526` | `.scratch/fx-ports-cleanup/04-jackpot-sparks/PLAN.md` | landed; elm-watch DX preserved |
| 05-audio-only-applyfx | done | `115e452` | `.scratch/fx-ports-cleanup/05-audio-only-applyfx/PLAN.md` | landed; round closed; elm-watch DX preserved |
| 06-backlog-peer-thin | backlog | — | — | not this round |

## Landed

- **01-shell-split** — `7ffc2a4` (2026-12-12): shell CSS/audio/peer split; thin `mediaCmd`; build copies public assets to `dist/`.
- **(parallel)** — `7512606` elm-watch DX (other chat [abc9aeac…](abc9aeac-8152-4eee-a19d-83cd9652443b))
- **02-reduced-settings** — `7a0af63` (2026-12-12): Elm owns sound + take `fly` ms; JS prep `skipsHeavy`; selective reduced-motion CSS; 147 tests
- **03-take-fx-elm** — `5446c7e` (2026-12-12): Elm take fly/+n/`got`; drop JS `seatEl`/`animTake`/`flyToChip`; thin jackpot bridge; 149 tests
- **04-jackpot-sparks** — `18e6526` (2026-12-12): Elm jackpot banner/particles + shout sparks; drop JS juice; 151 tests
- **05-audio-only-applyfx** — `115e452` (2026-12-12): mediaCmd unlock/sfx/buzz only; drop shout applyFx stub; round closed (06 backlog)

## Decisions

- **2026-12-12** — Interview C1–C6 **all rec**: local tracker; tickets 01–05 this round; 06 backlog; sequential; no stops; named SFX presets stay in JS.
- **2026-12-12** — Ledger `.scratch/fx-ports-cleanup/COORDINATOR.md`.
- **2026-12-12** — **Parallel agent** (other chat, not this coordinate run) landed `7512606` *Add elm-watch hot reload via npm run dev* on `coord/elm-rebuild` (Co-authored-by Grok Build). Owns `elm-watch.json`, `npm run dev`, README/LEGGIMI DX lines. FX cleanup agents must **not** wipe or rewrite those files unless coordinating. Transcript: [elm-watch DX](abc9aeac-8152-4eee-a19d-83cd9652443b).

## Open questions

_(none)_
