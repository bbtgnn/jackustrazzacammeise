# 02-local-table-module

## 1. plan
- **Do:** Design a deep Local Table module (prefer new `src/Local/Table.elm`; deepen `Local.Session` only if that yields a smaller interface) that owns local Table update, clocks, CPU schedule, and FX apply behind init/update/subs (or equivalent). Input is typed Local Match from `App.TablePlay` (`App.Local`); Main only forwards Msg/Cmd at the seam; `Domain.Match` stays pure rules; leave Host/Guest bulk for item 03; do not regress App FSM.
- **Why:** After 01, App guarantees Local Match at Table; callers still re-`Maybe` Match and Main still owns schedule/clock/FX orchestration — extract so Main thins and the seam is testable.
- **UAT:** none: internal
- **Seams (agent-decided):**
  1. **Primary — `Local.Table` begin/update + `Effect` list** (`tests/LocalTable.elm`): Match + `State` in → Match + `State` + effects out. Covers begin deal, CPU/`autoStep` schedule, human-tap AFK+Focus, `after`-style FX Media/ClearFx/ScheduleHold delay, clock `ExpireTimer`/`ExpireAfk`, answer/resume. No ports, no Host/Guest. Misses: Html, port wiring, Host `broadcastHost`.
  2. **Keep — `Local.Session` / `Local.Fx` pure helpers** (existing `tests/LocalSession.elm` / `tests/LocalFx.elm`): pacing/deal/diff stay unit-tested as today; Table composes them.
- **Landed:**
  - **Module:** new `src/Local/Table.elm` (not deepen `Local.Session` — Session stays pure deal/pacing; Table owns TEA orchestration).
  - **Interface sketch:**
    ```elm
    -- Match stays App SoT: Table takes Match in, returns Match out; Main syncMatch/enterLocal.
    type alias State =
      { paused, tLeft, scheduleId, afkLeft, winnerName
      , fxOverlay, fxGen, slapId, log, swapSel }

    type alias Config =
      { settings : Settings, menuOpen : Bool, seed : Int
      , autoForSeat : Int -> Bool }

    type Msg = Scheduled Int | Clock Float | HumanTap
             | Answer Match.Answer | Resume Bool | ClearFx Int

    type Effect
      = Schedule Int Int          -- sid, ms
      | Media (List Encode.Value) -- gated sfx/buzz
      | Focus String
      | SleepClearFx Int Int      -- gen, ms → Main FxClear

    begin : Config -> ( Match, State, List Effect )
    update : Msg -> Config -> Match -> State -> ( Match, State, List Effect )
    -- no subscriptions: Main keeps onAnimationFrameDelta / Process.sleep adapters
    ```
  - **Local-only vs Host-shared today (Main ~570–1050):**
    - Local-only: `beginMatch` (`App.enterLocal`).
    - Shared Local+Host via `App.match`: `runSchedule`, `afterMatch` (FX+schedule; Host adds `broadcastHost` / `host.fxq` / `waitSeq`), `applyAnswer`, `resumePlay`, `tickClock`.
    - Adapter: `schedule` → `Process.sleep` → `Scheduled`.
  - **Files:** add `src/Local/Table.elm`, `tests/LocalTable.elm`; wire `src/Main.elm`; leave `App.elm` / `Domain.Match` / Host-Guest bulk alone.
  - **Main keeps vs extracts:** see step 2.
  - **For 03:** Host/Guest continue on Main `afterMatch`/`runSchedule`/`tickClock` (+ `broadcastHost`); do not move online into `Local.Table`.
  - **agent-decided:** (1) new `Local.Table` not Session deepen; (2) Match in/out + `State`/`Effect`/`Msg`+`update`/`begin`; (3) Main owns Subs→Msg; (4) primary TDD `tests/LocalTable.elm`; (5) Local routes on `App.isLocalPlay`, Host keeps Main helpers until 03; (6) motion/`animate*` stay Main (react to overlay); (7) `Local.Session`/`Local.Fx` remain helpers Table calls.

## 2. implement
- **Do:** TDD `tests/LocalTable.elm` first (begin → schedule Step; human tap gate; FX Media/Schedule; clock AFK/timer; answer). Then extract into `src/Local/Table.elm`:
  - **Moves into Table:** local bodies of `beginMatch`, `runSchedule`, `afterMatch` (minus Host broadcast/fxq), `applyAnswer`, `resumePlay`, `tickClock` when play is Local; compose `Session.*` + `Fx.diff`/`gateSound`/`overlayFrom`/`scheduleHold`/`mediaCmds`/`slapCardId`.
  - **Main keeps as adapter:** full `Model`/`Msg`; `App.enterLocal` / `App.syncMatch` / `App.putMatch`; map `Effect` → `Cmd` (`schedule`, `Ports.mediaCmd`, `focusId`, `Process.sleep`→`FxClear`); `subscriptions` (`Clock`); views; motion anim; `menuOpen` chrome; Host/Guest paths still calling existing Main helpers.
  - **Stays for 03:** `broadcastHost`, Host `waitSeq`/`fxq`, Guest clock/FX apply, any shared Host use of Main `afterMatch`.
  - Preserve elm-watch / `npm run dev` DX; run `npm test` · `npm run build`.
- **Why:** Acceptance requires small interface, no re-`Maybe` Match for local Table, and tests at the module seam.
- **UAT:** Local Setup → start match → Table plays (CPU/human schedule, clocks, FX overlay/sfx) unchanged. Host/Guest smoke not regressed. `npm test` and `npm run build` green.
- **Landed:**
  - **Files:** `src/Local/Table.elm` (new), `tests/LocalTable.elm` (new), `src/Main.elm` (local forward + Effect→Cmd adapters). `App.elm` / `Domain.Match` untouched. Host/Guest still on Main helpers.
  - **Interface:** `Table.begin` / `Table.update` with `Config` + typed `Match` + `State` → `Match` + `State` + `List Effect` (`Schedule` / `Media` / `Focus` / `SleepClearFx`). Main routes Local via `App.isLocalPlay` + `applyLocal`/`applyLocalEnter` (`App.syncMatch` / `App.enterLocal`); maps Effects to `Process.sleep` / ports / focus.
  - **Tests:** 10 new in `tests/LocalTable.elm` (begin schedule; CPU Step; human wait; HumanTap; FX Media+Schedule; ExpireTimer; AFK wait; Resume; ClearFx). Existing LocalSession/LocalFx kept. Suite **184** total.
  - **Checks:** `npm test` PASS · `npm run build` PASS (no commit SHA yet).
  - **agent-decided extras:** `State.seed` + `Config.scheduleId`/`fxGen` priors so begin/rematch fold cleanly; motion anim stays in Main reacting to overlay/prompt deltas.

## 3. review
- **Do:** Review vs issue acceptance (interface, no re-Maybe, seam tests, checks); note App FSM regressions and Host/Guest leakage into the new module.
- **Why:** Catch incomplete extract or dual sources of truth before the single item commit.
- **UAT:** Review notes list pass/fail per acceptance checkbox.
- **Landed:**
  - **Acceptance:**
    - Small interface (begin/update + State/Effect) — **PASS**
    - Callers do not re-Maybe Match for local Table — **PASS** (Table takes typed `Match`; Main adapter still `isLocalPlay` + `App.match` unwrap — unavoidable without App API change)
    - Seam tests (`tests/LocalTable.elm`, 10 cases; suite 184) — **PASS**
    - Checks green — **PASS** (`npm test` 184 · `npm run build`)
  - **Spec/PLAN:** Match in/out + State/Effect; Main adapter for local; Domain.Match pure; App.elm untouched; Host/Guest not in `Local.Table` — OK. Host helpers remain on Main (03).
  - **must-fix:** Local `SetAuto True` still calls Main `afterMatch` / Match apply (dual SoT vs `Local.Table.afterMatch`) — route local auto-kick through `Table.update` (or equivalent Msg).
  - **should-fix:** Add Answer seam test (PLAN listed answer; suite has Resume/ClearFx only).
  - **nits:** Main `PauseMenu` mutates `paused` outside Table for local; post-`isLocalPlay` `Nothing` branches are dead; no Focus-effect assertion in tests.
  - **Verdict:** **needs-fix** (must-fix SetAuto local bypass before commit).

## 4. fix
- **Do:** Resolve must-fix review findings; re-run `npm test` · `npm run build`.
- **Why:** Land acceptance-clean tree for one commit.
- **UAT:** Same as implement UAT; findings closed or explicitly deferred with reason.
- **Landed:**
  - **must-fix:** Local `SetAuto True` now routes through `Table.AutoKick` → `Table.afterMatch` (autoResolve on human prompt / Step when waiting). Host keeps Main `afterMatch` until 03. Dual SoT for local auto-kick closed.
  - **should-fix:** Answer seam test added (`PickFromTarget` advances Reg pick → RegPlay + Schedule). Also AutoKick waiting/no-op tests.
  - **Deferred nits:** PauseMenu still sets `paused` on Main for local (needs `Table.Pause` + menu/motion stay Main — not worth expanding Msg for chrome); post-`isLocalPlay` `Nothing` branches left (dead but harmless adapter unwrap); Focus-effect assertion deferred (prompt Focus path covered by schedule code, no new fixture value beyond Answer).
  - **Checks:** `npm test` PASS (**187**) · `npm run build` PASS.
  - **Files:** `src/Local/Table.elm` (`AutoKick`), `src/Main.elm` (local SetAuto → Table), `tests/LocalTable.elm` (+3).

## 5. commit
- **Do:** ONE commit on `coord/elm-rebuild` for this item only; no push; no amend of others; no git config edits; no merge to main. Include PLAN landed notes + ledger row update in the same commit if dirty with the item.
- **Why:** Persist the Local Table seam as a reviewable unit.
- **UAT:** `git log -1` shows the item commit; working tree clean for committed paths.
- **Landed:** `da7a3f1c282ba235353ecd0141318ec3c2c81828` — Extract local Table play into deep `Local.Table` behind begin/update+Effects. Files: `src/Local/Table.elm`, `tests/LocalTable.elm`, `src/Main.elm`, tracker. Not pushed.
