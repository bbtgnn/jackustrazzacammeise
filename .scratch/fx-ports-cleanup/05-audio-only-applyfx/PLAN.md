# 05-audio-only-applyfx

## 1. plan
- **Do:** Map ACs and seams for final media-bridge shrink: unlock/sfx/buzz only; drop dead JS leftovers; bootstrap-only `index.html`; optional unused CSS keyframe trim; gather short parent UAT checklist. Preserve elm-watch DX.
- **Why:** Issue 05 ACs; close this round (06 backlog).
- **UAT:** Plan file exists with ordered steps, agent-decided seams, and parent UAT bullets.
- **Landed:** this file; AC mapping + seams + Parent UAT below.
- **AC mapping:**
  1. **No take/shout/jackpot/sparks/letters orchestration in `public/js`** — After 04, `audio-port.js` is already unlock/sfx/buzz; `peer-room.js` is PeerJS only; visual helpers gone. Remaining gap: `index.html` `applyFx` still special-cases `{t:"shout"}` → `audioInit` (no-op audio path; real shout audio is `sh_*` via sfx). Elm still ports `{t:"shout"}` from `mediaCmds`. Close by omitting Shout from ports + deleting the stub.
  2. **`index.html` inline script = bootstrap + port subscribe only** — Keep: base-href fix, Elm init + reducedMotion flag, peer attach, `mediaCmd` → audio handler, settings localStorage, one-shot pointerdown `audioInit`. Delete shout branch / any FX orchestration beyond forwarding mediaCmd.
  3. **`npm test` + `npm run build` pass** — Flip LocalFx expectations that still assert shout is ported; keep encode/decode of toast/shout/take for overlay/codec tests (not port traffic).
  4. **Rough LOC: audio-port + peer-room only substantial JS; shell HTML tiny** — Confirm no new JS modules; `index.html` stays ~bootstrap size; do not touch `elm-watch.json`, `npm run dev` / `scripts/dev.mjs`, `sync:public`.
- **Agent-decided seams:**
  1. **`mediaCmds` ports only Sfx + Buzz (pure)** — Filter `Shout` → `Nothing` (same as Toast/Take). Shout audio already emitted as `Sfx ("sh_" ++ w)` via `shoutFx`. Drop unused `Speed` first arg (`mediaCmds _` → `mediaCmds` / `mediaCmds : List Fx -> …`); update Main call sites + tests.
  2. **`encode` / `decoder` keep toast/shout/take** — Still used for round-trip tests and Fx model completeness; not sent on `mediaCmd` after seam 1. Do not delete overlay types.
  3. **`index.html` applyFx collapse** — Remove `e.t === "shout"` stub. Prefer `app.ports.mediaCmd.subscribe(audio.handleMediaCmd)` (or 2-line null-guard wrapper). No visual FX names left in the IIFE.
  4. **Dead JS inventory = already empty (verify)** — `rg` must stay empty for `letters|showToast|animTake|flyToChip|seatEl|RAINBOW|skipsHeavy|function (jackpot|sparks)` under `public/` (exclude nothing needed). Do not edit `oracle/`.
  5. **CSS optional trim = no-op** — Toast/shout/jp/star/fly/got keyframes are Elm-owned and still referenced in `public/styles.css`. Do not strip. Only delete a keyframe if implement proves zero selectors reference it (unlikely).
  6. **HARD: preserve elm-watch DX** — Never rewrite `elm-watch.json`, `scripts/dev.mjs`, `package.json` `dev`/`sync:public`, or parallel DX README/LEGGIMI lines from `7512606`.
- **Parent UAT** (human browser / DevTools — copy into implement/commit notes):
  - [ ] Local/dev: play a take with fly +/+n; toast and shout overlays still appear (Elm), with `sh_*` audio when sound on.
  - [ ] Big take: jackpot banner + particles still Elm-side; no JS juice.
  - [ ] DevTools: subscribe or log `mediaCmd` payloads — only `{t:"sfx",…}` / `{t:"buzz",…}` (or unlock if any); never `toast` / `shout` / `take` / `jackpot`.
  - [ ] Sound off in settings: visuals remain; no SFX.
  - [ ] `rg` under `public/` for `letters|animTake|flyToChip|jackpot|sparks|RAINBOW|skipsHeavy` → no orchestration hits in `js/` / inline script (CSS class `.jp`/`.star` OK).
  - [ ] `npm test` + `npm run build` green; `npm run dev` still starts (elm-watch DX untouched).

## 2. implement
- **Do:** TDD per `/Users/giovanniabbatepaolo/.agents/skills/tdd/SKILL.md` at seams above (agent-decide; do not ask user).
  1. Red: update `tests/LocalFx.elm` — `mediaCmds` omits shout (and toast/take); sound=False gated cmds empty of non-sfx/buzz; drop/adjust Speed arg in calls; rename “keeps … shout” tests.
  2. Green: `src/Local/Fx.elm` `mediaCmds` filters Shout; drop unused Speed param; refresh doc comment (“unlock/sfx/buzz only”).
  3. `src/Main.elm`: `Fx.mediaCmds …` call sites without Speed.
  4. `public/index.html`: delete shout `applyFx` branch; subscribe audio-only handler; keep bootstrap + settings + peer + pointerdown unlock.
  5. Verify no dead JS leftovers; CSS trim only if orphan keyframes found (expect no-op).
  6. Do **not** edit `elm-watch.json`, `scripts/dev.mjs`, `package.json` `dev`/`sync:public`. Run `npm test` + `npm run build`.
- **Why:** Deliver all issue 05 ACs on `coord/elm-rebuild` @ `18e6526`+ (preserve later elm-watch DX commits).
- **UAT:** Parent UAT checklist in §1; expect `mediaCmds` never emits shout; `applyFx` shout stub gone; 151+ tests; build copies public → dist via existing `sync:public`.
- **Landed:**
  - `tests/LocalFx.elm`: `mediaCmds` calls drop Speed; shout omitted; sound=False → `[]`; ports-only-sfx/buzz assertion; removed unused `mediaTypeIsNotAudioOnly`.
  - `src/Local/Fx.elm`: `mediaCmds : List Fx -> …` allowlists Sfx/Buzz only (filters Toast/Shout/Take); doc = unlock/sfx/buzz.
  - `src/Main.elm`: both `Fx.mediaCmds` call sites without `settings.tk`.
  - `public/index.html`: removed shout `applyFx` stub; `mediaCmd.subscribe` → null-guard + `audio.handleMediaCmd`.
  - Dead-JS `rg` under `public/` clean; CSS trim no-op (toast/shout/jp/star/fly still Elm-referenced).
  - Agent-decided: explicit Sfx/Buzz allowlist (vs catch-all minus filters); 2-line null-guard subscribe (plan preferred).
  - Checks: `npm test` **151 passed**; `npm run build` success; elm-watch DX files untouched.

## 3. review
- **Do:** Lightweight code-review vs issue 05 ACs (Standards + Spec). Skill: `/Users/giovanniabbatepaolo/.agents/skills/code-review/SKILL.md`.
- **Why:** Catch leftover shout port / applyFx stub, visual orchestration in JS, elm-watch DX trampling, scope creep into peer thinning (06).
- **UAT:** none: internal — review findings listed.
- **Landed:**
  - Reviewed uncommitted WT vs `HEAD` (`cd66524`): `index.html`, `Local/Fx.elm`, `Main.elm`, `tests/LocalFx.elm`.
  - HARD CONSTRAINT Pass — elm-watch DX files identical to HEAD.
  - Spec: all 4 ACs Pass; Standards: 0 hard findings; must-fix **0** (nice-to-have: stale “jackpot” wording in mediaCmds doc/test name).
  - Re-checked: `npm test` 151 passed; `npm run build` OK.
  - Findings: `.scratch/fx-ports-cleanup/05-audio-only-applyfx/REVIEW.md`

## 4. fix
- **Do:** Apply review must-fix; re-run `npm test` + `npm run build`.
- **Why:** Leave tree merge-ready for commit.
- **UAT:** Same as implement UAT / Parent UAT after fixes.
- **Landed:** no-op — REVIEW.md must-fix **0**; nice-to-have (stale “jackpot” in mediaCmds doc/test name) skipped per policy. Code unchanged; tests/build not re-run (no code delta).

## 5. commit
- **Do:** Commit on `coord/elm-rebuild`; push `origin/coord/elm-rebuild` (never main). Check off issue 05 ACs. Update this plan + `.scratch/fx-ports-cleanup/COORDINATOR.md` ledger with SHA; note round closed (06 remains backlog).
- **Why:** Persist item 05; close this cleanup round.
- **UAT:** `git log -1` shows commit; remote branch updated; issue ACs checked; Parent UAT bullets still in this plan for human smoke.
- **Landed:** `f93eb78` on `coord/elm-rebuild`; pushed `origin/coord/elm-rebuild`; issue ACs checked + Status done; COORDINATOR round closed (05 done; 06 backlog); Parent UAT bullets remain in §1 for human smoke.
