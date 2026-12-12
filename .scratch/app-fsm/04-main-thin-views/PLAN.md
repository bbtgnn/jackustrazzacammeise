# 04-main-thin-views

## 1. plan
- **Do:** Design typed View modules that own Setup / Match-Table / Guest-Table / Over Html (plus shared card/FX helpers), taking phase-shaped state — not a shallow dump of Main’s mega-`Model`; Main becomes Browser.element wiring that projects Model → view State and dispatches App FSM + Local/Host/Guest Table adapters; no behaviour change.
- **Why:** After 01–03, update play is behind App + Table modules; Main is still ~4030 LOC mostly because views (`viewOnlinePanel`~1991, `viewSetup`~2376, `viewGuestTable`~2552, `viewTable`~3128, `viewOver`~3641 + helpers) still live there. Extract markup so Main thins without regressing play.
- **UAT:** none: internal
- **Seams (agent-decided):**
  1. **Primary — `View.Setup`** (`src/View/Setup.elm`): Setup shell + local roster + online create/join/lobby panel. Typed `State` (mode, settings, onlineCode, onlineStatus, connection slice, hostCpuFill) + polymorphic `Config msg` (event constructors). Misses: settings persist / Conn lifecycle (Main update).
  2. **Primary — `View.Table`** (`src/View/Table.elm`): Local/Host Match felt — `viewTable`, `seatChip`, `promptOverlay`, `pauseOverlay`, act title/subtitle. Typed `State` = `Match` + `TableChrome` (paused, menuOpen, tLeft, afkLeft, slapId, log, fxOverlay, swapSel, motion, reducedMotion, settings, mode/role Local|Host) — **not** full `Model`, **not** Guest Snapshot. Misses: Guest Html → `View.GuestTable`.
  3. **Primary — `View.GuestTable`** (`src/View/GuestTable.elm`): Guest Snapshot felt — `viewGuestTable`, `guestSeatChip`, guest prompt/pause/menu overlays. Typed `State` = `Snapshot` + guest chrome (`displayTl`/fx/paused/menuOpen/…) + Conn slice (me, code, peersN). Guest never takes `Match`. Misses: Match path → `View.Table`.
  4. **Primary — `View.Over`** (`src/View/Over.elm`): Local/Host `viewOver` + Guest `viewGuestOver` as two entry points with distinct typed inputs (Match ranking + winnerName + Host rematch flag vs Snapshot `go` rank/st). Shared shell/modal chrome via `View.Shared`.
  5. **Shared — `View.Shared`** (`src/View/Shared.elm`): `viewCard` / `viewCardArr`, `fxOverlays`, `takeFlyNodes`, spark/toast/shout/jackpot letter helpers, `dialogAttrs`/`dialogTitle`, AFK bars. Pure-ish Html helpers parameterized by overlay/motion/reducedMotion — no Model.
  6. **Keep — App FSM + Table modules** (`App`, `Local.Table`, `Online.HostTable`, `Online.GuestTable`): unchanged APIs; views consume `App.match` / `App.snapshot` projections built in Main, not dual SoT.
- **Landed (planner decisions — implement follows):**
  - **Module layout (agent-decided):** `View.Setup`, `View.Table`, `View.GuestTable`, `View.Over`, `View.Shared` under `src/View/`. Guest stays its own module (Snapshot-typed) rather than stuffing into `View.Table`. Do **not** create a `MainView` mega-module that takes `Model`. `elm.json` already has `"src"` root — no path change.
  - **View interfaces (typed state, not mega-Model):**
    ```elm
    -- View.Setup
    type alias State =
      { mode : Mode          -- Local | Online (move Mode next to Setup or share via thin alias)
      , settings : Settings
      , onlineCode : String
      , onlineStatus : String
      , connection : Conn.Connection
      , hostCpuFill : Int
      }
    type alias Config msg = { … event constructors for Setup/Online panel … }
    view : Config msg -> State -> Html msg

    -- View.Table (Local / Host Match only)
    type alias Role = Local | Host
    type alias Chrome =
      { paused, menuOpen, tLeft, afkLeft, slapId, log, swapSel
      , fxOverlay, motion, reducedMotion, settings, role, mode }
    type alias State = { match : Match.Match, chrome : Chrome }
    type alias Config msg = { humanTap, pauseMenu, resume, quitOrLeave, pickTarget, playDrawn
                            , swapToggle, swapFinish, answer, setSpeed, setAuto, motionMsg, … }
    view : Config msg -> State -> Html msg

    -- View.GuestTable
    type alias ConnSlice = { me : Maybe String, code : Maybe String, peersN : Int, onlineCode : String }
    type alias Chrome =
      { displayTl, paused, menuOpen, slapId, fxOverlay, motion, reducedMotion, settings, winnerName }
    type alias State = { snap : Protocol.Snapshot, chrome : Chrome, conn : ConnSlice }
    view : Config msg -> State -> Html msg

    -- View.Over
    viewMatch : Config msg -> { winnerName, seats ranking from Match, isHost, mode, motion, fx… } -> Html msg
    viewGuest : Config msg -> { winner/rank/st from Snapshot.go | fallbacks, motion, fx… } -> Html msg

    -- View.Shared
    viewCard : Maybe Int -> Match.Card -> Int -> Html msg   -- msg-neutral card markup
    viewCardArr : Maybe Int -> Protocol.CardArr -> Int -> Html msg
    fxOverlays : { overlay, motion, reducedMotion } -> (MotionMsg -> msg) -> Html msg
    -- + takeFlyNodes, dialogAttrs, afk bars, letter helpers
    ```
  - **Msg strategy (agent-decided):** polymorphic `Html msg` + `Config msg` of constructors built in Main from existing `Msg` constructors — **no** new wrapper Msgs / `Html.map` layers, **no** circular `View`→`Main` import, **no** extracting a shared Msg module this item. Behaviour-identical event wiring.
  - **What Main keeps vs moves:**
    - **→ View.\*:** all Setup/Table/Guest/Over markup and view-only helpers listed above (~1991–2158 online panel; ~2352–3970 view tree except update-side `animate*`).
    - **Main keeps:** `Model` / `Msg`; `init` / `update` / `subscriptions`; App FSM sync; Local/Host/Guest Table adapters + Effect→Cmd + port wiring; Conn lifecycle; `persist` / settings / roster mutators; `seatIsAuto` / `seatIsCpu` (update + pass into view Config where prompts need them); **`animateToast` / `animateShout` / `animateModal`** (update reacts to overlay — stay Main); thin `view` that cases `App.isSetup` / `isTable` / guest vs match / `isOver` and projects Model → View State + Config.
    - **Model shape:** leave flat chrome fields mirroring Table States for this item (no nested Model refactor); views project slices. Peer/Conn thinning stays **05**.
  - **Constraints:** GLOSSARY; App FSM; Local.Table / HostTable / GuestTable seams stay; Pages stays JS on `main`; preserve elm-watch / `npm run dev`; branch `coord/elm-rebuild` tip `82ca1ef`; **do not change behaviour** — view extraction + thinning wiring only.
  - **TDD (agent-decided):** **skip** markup tests (Html brittle; no existing view suite). Optional only if a pure helper moves cleanly (`shoutSpec`, `actTitle`/`actSubtitle`) — not required for acceptance. Rely on existing `npm test` suite + browser smoke Setup + local Table.
  - **Line-count target (agent-decided):** Main ~4030 → **≤ ~2200** (extract ~1800+ view LOC); stretch ≤2000 if Shared absorbs cleanly. Success = substantial drop + Main is wiring, not exact LOC.
  - **Files:** add `src/View/{Setup,Table,GuestTable,Over,Shared}.elm`; thin `src/Main.elm`; leave `App.elm` / Table modules / Domain alone unless a tiny Mode/alias move is required for Setup State.
  - **agent-decided summary:** (1) five View modules as above; (2) typed State + Config msg, not Model dump; (3) Guest separate from Match Table; (4) Main keeps update/adapters/`animate*`; (5) skip view TDD; (6) no behaviour / App / Table API change.

## 2. implement
- **Do:** Extract Html into `View.Setup` / `View.Table` / `View.GuestTable` / `View.Over` / `View.Shared` per seams above; Main `view` only projects Model→State + Config and dispatches by App phase / guest vs match; leave update/Table/App behaviour untouched; preserve elm-watch / `npm run dev`. Run `npm test` · `npm run build` before returning.
- **Why:** Acceptance requires Setup/Table/Over (and Guest) behind small typed interfaces and Main no longer owning bulk markup, with checks green.
- **UAT:** Browser: Setup screen → start local Match → see Table felt/act/pause; Online setup panel still renders. `npm test` and `npm run build` green; Main LOC substantially down (target ≤~2200).
- **Landed:**
  - **Files added:** `src/View/Setup.elm`, `src/View/Table.elm`, `src/View/GuestTable.elm`, `src/View/Over.elm`, `src/View/Shared.elm`
  - **Files thinned:** `src/Main.elm` — `view` projects Model→typed State + Config; update/adapters/`animate*`/`persist`/Conn stay
  - **Interfaces:** `Setup.State` + `Config msg`; `Table.State` (`Match` + `Chrome`) + `Config msg` (Local|Host Role); `GuestTable.State` (`Snapshot` + chrome + `ConnSlice`) + `Config msg`; `Over.viewMatch` / `Over.viewGuest` with distinct typed inputs; `Shared` card/FX/dialog/AFK helpers — no Model dump
  - **Main LOC:** 4030 → 2422 (substantial drop; ~200 over ≤2200 target due to projection helpers + Mode mapping kept in Main)
  - **Deviations:** (1) `Mode` remains defined in Main; `View.Setup.Mode` mirrored + mapped at boundary (avoids View owning Model Mode / circular import). (2) LOC 2422 vs ≤~2200 — wiring-only, behaviour unchanged.
  - **Checks:** `npm test` PASS (204); `npm run build` PASS
  - **Unchanged:** App / Local.Table / HostTable / GuestTable APIs; update behaviour; elm-watch / `npm run dev` DX; no commit

## 3. review
- **Do:** Review vs issue acceptance (typed view interfaces, Main thinned, no mega-Model dump, behaviour unchanged, checks); flag Model leakage into View.*, Guest Match imports, App/Table regressions, broken elm-watch DX.
- **Why:** Catch shallow dump or incomplete extract before the item commit.
- **UAT:** Review notes list pass/fail per acceptance checkbox.
- **Landed:**
  - **Acceptance:**
    - [x] Setup / Table / Over Html extracted behind small typed view interfaces (`View.{Setup,Table,GuestTable,Over,Shared}` + `Config msg`)
    - [x] `Main.elm` no longer owns bulk markup (`view` = App-phase dispatch + Model→State projection; only leftover Html is empty `text ""`)
    - [x] UI smoke: Setup → `Si gioca!` → local Table (`#game`, seats, act/pause) on `http://127.0.0.1:4173/`
    - [x] Checks green: `npm test` 204 PASS · `npm run build` PASS
  - **Main LOC:** 2422 (4030 → 2422; substantial; ~200 over ≤~2200 stretch — wiring/projection only)
  - **Seam checks:** No mega-Model dump into View.*; GuestTable Snapshot-only (no Match import); Table Match-only; Over has distinct Match/Guest entry points; App / Local.Table / HostTable / GuestTable APIs untouched; elm-watch/`npm run dev` currently ✅ (transient import errors mid-implement, recovered)
  - **Findings:**
    - **must-fix:** none
    - **should-fix:** none blocking; Mode dual (`Main.Mode` + `View.Setup.Mode` mapped) is intentional deviation — fine for this item
    - **nit:** `Over.MatchState` takes `Maybe Match.Match` (only for seat ranking) — could project rank list in Main; LOC stretch miss noted in implement
  - **Verdict:** **pass**

## 4. fix
- **Do:** Resolve must-fix review findings; re-run `npm test` · `npm run build`.
- **Why:** Land acceptance-clean tree for one commit.
- **UAT:** Same as implement UAT; findings closed or explicitly deferred with reason.
- **Landed:**
  - **Production changes:** none (review must-fix empty)
  - **Deferred nits (unchanged):** Mode dual-map in Main; `Over.MatchState` uses `Maybe Match` for ranking only; Main LOC ~2422 (~200 over ≤2200 stretch)
  - **Checks:** `npm test` PASS (204) · `npm run build` PASS
  - **Blockers:** none

## 5. commit
- **Do:** ONE commit on `coord/elm-rebuild` for this item only; no push; no amend of others; no git config edits; no merge to main. Include PLAN landed notes + ledger row update in the same commit if dirty with the item.
- **Why:** Persist view extraction as a reviewable unit.
- **UAT:** `git log -1` shows the item commit; working tree clean for committed paths.
- **Landed:** `5056480193b1c460cd8eeed5717e87c5556c761b` — Extract Setup/Table/Guest/Over Html into typed `View.*` modules with `Config msg` so Main is phase dispatch and Model→State projection only. Files: `src/View/{Setup,Table,GuestTable,Over,Shared}.elm`, thinned `src/Main.elm`, tracker. Main 4030→2422; 204 tests. Not pushed.
