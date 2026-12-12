# Review: 05-audio-only-applyfx

**Fixed point:** `HEAD` (`cd66524`) vs working tree (uncommitted item 05).  
**Diff:** `public/index.html`, `src/Local/Fx.elm`, `src/Main.elm`, `tests/LocalFx.elm` (+37/−40).  
**HARD CONSTRAINT:** `elm-watch.json`, `scripts/dev.mjs`, `package.json` `dev`/`sync:public` — **untouched** (identical to HEAD).

## Standards

No `CODING_STANDARDS.md` / `CONTRIBUTING.md` in repo; README only covers run/dev. Smell baseline applied; repo docs do not override.

- **No hard documented-standard violations** in the diff.
- **Judgement — none material:** Explicit Sfx/Buzz allowlist in `mediaCmds` is clearer than the prior catch-all `_` (avoids silently porting new Fx variants). Inline null-guard subscribe matches plan; not Middle Man noise.
- **Nice-to-have:** Doc on `mediaCmds` still names “jackpot” though `Fx` has no Jackpot constructor (overlay-only). Test title `mediaCmds omits take and jackpot; …` is slightly stale for the same reason.

**Standards summary:** 0 hard findings; worst = stale jackpot wording in comment/test name (cosmetic).

## Spec

Spec: `.scratch/fx-ports-cleanup/issues/05-audio-only-applyfx.md` (+ plan seams).

| AC | Verdict | Evidence |
|----|---------|----------|
| No take/shout/jackpot/sparks/letters orchestration in `public/js` | **Pass** | `rg` under `public/js` + inline script clean; shout `applyFx` stub removed; only `audio-port.js` + `peer-room.js` remain |
| Inline `index.html` script = bootstrap + port subscribe only | **Pass** | Base-href, Elm init, peer attach, mediaCmd→audio, settings LS, one-shot `audioInit`; no FX orchestration |
| `npm test` + `npm run build` pass | **Pass** | Re-verified: 151 tests passed; build + `sync:public` success |
| Rough LOC: audio-port + peer-room only substantial JS; shell HTML tiny | **Pass** | `index.html` 74 LOC; JS = 203 + 368 LOC; no new modules |

- **Missing/partial:** none.
- **Scope creep:** none (encode/decoder keep toast/shout/take; peer-room untouched; no CSS keyframe strip — per plan no-op).
- **Wrong implementation:** none — `mediaCmds` filters Shout; shout audio remains `Sfx ("sh_" ++ w)` via `shoutFx`; Speed dropped from signature; Main call sites updated.

**Spec summary:** 0 findings; worst = n/a.

## Must-fix

*(none)*

## Nice-to-have

1. Align `mediaCmds` doc / remaining “jackpot” test name with `Fx` constructors (overlay-only jackpot).

## AC rollup

All four issue ACs **Pass**. Must-fix count: **0**. HARD CONSTRAINT: **Pass**.
