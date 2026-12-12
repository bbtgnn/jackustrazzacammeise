# 03-online-table-module

## 1. plan
- **Do:** Design deep Host/Guest Table modules that own online Table update + orchestration (schedule/clock/FX/broadcast/snapshot-apply), taking typed Host Match / Guest Snapshot from `App.TablePlay`; Main only adapts ports, App FSM sync, Conn lifecycle, and subscriptions; leave view bulk for 04; do not regress `Local.Table` or App FSM.
- **Why:** After 02, Local play is behind `Local.Table`; Main still owns Host/Guest Table as sprawling helpers (`runSchedule`/`afterMatch`/`tickClock`/`broadcastHost`/`applyGuestAccepted`/…). Extract so Snapshot/Match roles stay clear and the online seam is testable.
- **UAT:** none: internal
- **Seams (agent-decided):**
  1. **Primary — `Online.HostTable` begin/update + `Effect` list** (`tests/OnlineHostTable.elm`): typed `Match` + Host Table `State` in → Match + State + effects out. Covers online begin/rematch deal, schedule (CPU/auto/human wait + `waitSeq`), after-style FX + `fxq`, answer/resume/AutoKick, clock AFK/timer, Broadcast. Calls existing `Online.Host` for snapshot/bindings/act helpers — does not reimplement wire codecs. Misses: Html, port send, Conn lobby, peer presence leave/rejoin (Main keeps adapter that then calls HostTable).
  2. **Primary — `Online.GuestTable` apply/update + `Effect` list** (`tests/OnlineGuestTable.elm`): Snapshot + Guest chrome `State` (+ `Guest.GuestState` ep/seq) in → state + effects out. Covers Accepted-st FX Media/ClearFx, display clock tick, HumanTap → `EmitAct`, closed/ignored/invalid as pure results for Main to map to Conn. Misses: Html guest overlays (04), port emit wiring.
  3. **Keep — `Online.Host` / `Online.Guest` / `Online.Protocol`** (existing `tests/OnlineHost.elm` / `OnlineGuest.elm` / `OnlineProtocol.elm`): bindings, `interpretAct`, `makeSnapshot`, `applySt`, codecs stay unit-tested; Table modules compose them.
  4. **Keep — `Local.Table`** (`tests/LocalTable.elm`): Local path untouched; no Host broadcast leakage into Local.
- **Landed:**
  - **Module layout (agent-decided):** new `src/Online/HostTable.elm` + `src/Online/GuestTable.elm` — **not** deepen `Online.Host` / `Online.Guest`. Host/Guest already own wire/bindings/applySt (different seam); Table modules mirror `Local.Table` TEA orchestration. Smaller caller interface than stuffing schedule/clock into Host.elm (~868 LOC already).
  - **Interface sketch:**
    ```elm
    -- Online.HostTable
    -- Match stays App SoT (Host): take Match in, return Match out; Main syncMatch/enterHost/rematchHost.
    type alias State =
      { paused, tLeft, scheduleId, afkLeft, winnerName
      , fxOverlay, fxGen, slapId, log, swapSel, seed
      , waitSeq, fxq, pauseSeat, episode, seq }  -- broadcast-relevant Host wire

    type alias Config =
      { settings : Settings, menuOpen : Bool
      , bindings : List Host.Binding
      , autoForSeat : Int -> Bool }

    type Msg
      = Scheduled Int | Clock Float | HumanTap
      | Answer Match.Answer | Resume Bool | ClearFx Int | AutoKick
      | Pause { pauseSeat : Int }   -- optional if PauseMenu routes through Table

    type Effect
      = Schedule Int Int
      | Media (List Encode.Value)
      | Focus String
      | SleepClearFx Int Int
      | Broadcast                 -- Main → Host.makeSnapshot + Ports.peerCmd st

    begin : Config -> { plans, seed, minSeconds } -> ( Match, State, List Effect )
    rematch : Config -> { plans, seed, minSeconds, prior : Match } -> ( Match, State, List Effect )
    update : Msg -> Config -> Match -> State -> ( Match, State, List Effect )

    -- Online.GuestTable
    type alias State =
      { fxOverlay, fxGen, slapId, winnerName, paused, swapSel, log, tLeft }

    type alias Config = { settings : Settings, menuOpen : Bool, me : Maybe String }

    type Msg = Clock Float | HumanTap | ClearFx Int | Apply Protocol.Snapshot

    type Effect
      = Media (List Encode.Value)
      | SleepClearFx Int Int
      | EmitAct Protocol.Action
      | Focus String

    type ApplyOut
      = Applied Guest.GuestState State (List Effect)
      | Closed | Ignored | Invalid

    apply : Protocol.Snapshot -> Config -> Guest.GuestState -> State -> ApplyOut
    update : Msg -> Config -> Guest.GuestState -> State -> ( Guest.GuestState, State, List Effect )
    -- Apply path may fold into update (Apply snap); either shape OK if tests hit the seam.
    ```
  - **What moves out of Main vs Main keeps (adapter):**
    - **→ HostTable:** Host bodies of `runSchedule`, `afterMatch` (incl. `fxq` + Broadcast), `applyAnswer`, `resumePlay`, `tickClock`, Host `HumanTap`/`AutoKick`/`SetAuto` kick; deal/schedule half of `beginOnlineMatch` / `rematchOnline` (Match+State+Effects; Main still steps Conn + `App.enterHost`/`rematchHost`).
    - **→ GuestTable:** `applyGuestAccepted` FX/chrome fold; `guestHumanTap` gate → `EmitAct`; guest `Clock` → `Guest.tickDisplayTl` + State.tLeft; compose `Guest.applySt`.
    - **Main keeps:** full `Model`/`Msg`; `App.enterHost` / `syncMatch` / `rematchHost` / `syncGuest` / `putSnapshot`; map Effects → Cmd (`schedule`, `Ports.mediaCmd`/`peerCmd`, focus, `Process.sleep`→FxClear, `Broadcast`→existing `Host.makeSnapshot`+encode); `subscriptions`; Conn join/lobby/leave/`handlePeerMsg` decode; `handleHostAct` → `Host.interpretAct` then HostTable Msg; presence leave/rejoin (`applyHostPresence`) then HostTable afterMatch-equivalent; `hostHeartbeat` / `markHostSent` (thin Broadcast trigger); motion anim reacting to overlay; **all views** (guestSeatChip/prompt overlays → 04); Local.Table path unchanged.
  - **Host authoritative / Guest Snapshot / Protocol:**
    - HostTable alone advances `Domain.Match`; every authoritative change ends with `Broadcast` Effect; Main builds Snapshot via `Host.makeSnapshot` + `Host.encodeEmitSt` → `st` port.
    - Guest never mutates Match; GuestTable applies Host `st` Snapshot only (`Guest.applySt` seq/e dedupe); intents leave as `EmitAct` → `Guest.encodeEmitAct` → `act` port; Host `handleHostAct` maps act → HostTable update.
    - GLOSSARY locked: Guest = Snapshot, Host = Match (`App.TablePlay`).
  - **Shared vs Host-only helpers:** Local already owns local afterMatch inside `Local.Table`. Main’s remaining `afterMatch`/`runSchedule`/`tickClock`/`applyAnswer`/`resumePlay` are **Host-only** after 02 — move into HostTable (plus Broadcast/`waitSeq`/`fxq`). Do **not** share a module with Local; duplicate-shaped schedule/FX logic behind two deep seams is fine (Host adds broadcast). Delete Main Host copies once HostTable wired.
  - **Explicit constraints:** do not touch Local Table routing (`App.isLocalPlay` → `Local.Table`); do not change App FSM shape/API unless a tiny helper is required for typed unwrap; do not move view bulk (04); preserve elm-watch / `npm run dev` DX.
  - **TDD first:** `tests/OnlineHostTable.elm` (begin schedules; CPU Step; human wait+Broadcast; Answer; clock ExpireTimer/AFK; AutoKick; Broadcast effect present after after-path) then `tests/OnlineGuestTable.elm` (Apply Accepted → Media; Ignored/Closed; HumanTap EmitAct when mine; Clock displayTl). Extend existing OnlineHost/OnlineGuest only if Table composition exposes a gap.
  - **Files:** add `src/Online/HostTable.elm`, `src/Online/GuestTable.elm`, `tests/OnlineHostTable.elm`, `tests/OnlineGuestTable.elm`; wire `src/Main.elm`; leave `App.elm` / `Domain.Match` / `Local.Table` alone; Host/Guest/Protocol stay helpers.
  - **agent-decided:** (1) new HostTable+GuestTable not deepen Host/Guest; (2) Match/Snapshot in/out + State/Effect like Local.Table; (3) `Broadcast`/`EmitAct` Effects — Main owns ports; (4) primary TDD OnlineHostTable then OnlineGuestTable; (5) Host afterMatch stays Host-only copy not shared with Local; (6) views wait for 04; (7) PauseMenu may stay Main chrome mutating pause + Broadcast adapter if expanding Msg is noisy — prefer HostTable.Pause if extract is clean.

## 2. implement
- **Do:** Follow TDD skill at `/Users/giovanniabbatepaolo/.agents/skills/tdd/SKILL.md` (red→green, one vertical slice, seams above only). Write failing `tests/OnlineHostTable.elm` / `tests/OnlineGuestTable.elm` first, then extract into `src/Online/HostTable.elm` + `src/Online/GuestTable.elm`. Wire Main: Host routes (`App.isHostPlay` / `isOnlineHost`) → HostTable; Guest routes → GuestTable; map Effects→Cmd; remove Host-only Main helpers once unused. Do **not** change Local.Table call sites. Preserve elm-watch / `npm run dev`. Run `npm test` · `npm run build` before returning.
- **Why:** Acceptance requires Host/Guest paths out of Main bulk, clear Snapshot/Match roles, and seam tests; TDD locks the Local.Table-shaped interface before the move.
- **UAT:** Host lobby → start match → Table plays (schedule/clock/FX) + Guests receive `st`; Guest tap/answer emits `act` and mirrors Snapshot; Local Setup→Table unchanged. `npm test` and `npm run build` green.
- **Landed:**
  - **Files:** `src/Online/HostTable.elm` (new), `src/Online/GuestTable.elm` (new), `tests/OnlineHostTable.elm` (new), `tests/OnlineGuestTable.elm` (new), `src/Main.elm` (Host/Guest forward + Effect→Cmd adapters; removed Main `runSchedule`/`afterMatch`/`applyAnswer`/`resumePlay`/`tickClock`/`guestHumanTap`/`applyGuestAccepted`). `App.elm` / `Domain.Match` / `Local.Table` untouched. `Online.Host` / `Online.Guest` / `Online.Protocol` stay helpers.
  - **Interface:**
    - `HostTable.begin` / `rematch` / `update` — `Config` + typed `Match` + `State` → `Match` + `State` + `List Effect` (`Schedule` / `Media` / `Focus` / `SleepClearFx` / `Broadcast`). `Msg` includes `Pause` + `Commit` (presence after-path). Deal args carry `{ plans, seed, minSeconds, scheduleId, fxGen }`.
    - `GuestTable.apply` / `update` — Snapshot + `Guest.GuestState` + chrome `State` → `ApplyOut` (`Applied`/`Closed`/`Ignored`/`Invalid`) or update triple; Effects `Media` / `SleepClearFx` / `EmitAct` / `Focus`.
    - Main: `applyHost`/`applyHostEnter`/`applyHostRematch`/`mapHostEffects` (Broadcast → existing `broadcastHost`); `applyGuest`/`mapGuestEffects`; Local.Table path unchanged.
  - **Tests:** 11 in `tests/OnlineHostTable.elm` (begin Schedule+Broadcast; CPU Step; human wait+waitSeq; HumanTap; FX+fxq; ExpireTimer; AFK; Answer; Resume; Pause; AutoKick). 6 in `tests/OnlineGuestTable.elm` (Apply Media; Ignored; Closed; HumanTap EmitAct; not-mine; Clock displayTl). Suite **204** total.
  - **Checks:** `npm test` PASS (**204**) · `npm run build` PASS (no commit SHA yet).
  - **agent-decided extras:** `HostTable.Pause` + `Commit` Msg (presence / peer pause); Deal record includes `scheduleId`/`fxGen` priors; Guest motion/conn lobby→match stay Main adapter around `GuestTable.apply`; DoAuto no-op AutoKick still `broadcastHost`.

## 3. review
- **Do:** Review vs issue acceptance (Host/Guest no longer Main bulk; Snapshot/Match roles; online tests extended; checks); flag Local.Table regressions, App FSM dual SoT, Broadcast skipped paths, Guest Match leakage.
- **Why:** Catch incomplete extract or authority bugs before the item commit.
- **UAT:** Review notes list pass/fail per acceptance checkbox.
- **Landed:**
  - **Acceptance:**
    - Host/Guest Table no longer Main update bulk — **pass** (Main helpers `runSchedule`/`afterMatch`/`tickClock`/`applyAnswer`/`resumePlay`/`guestHumanTap`/`applyGuestAccepted` gone; update is thin `HostTable`/`GuestTable` + Effect adapters; Main ~4368→4013; views still Main → 04)
    - Snapshot/Match roles clear — **pass** (`HostTable` takes/returns `Match`; `GuestTable` only Snapshot/`GuestState`/chrome; Guest never imports Match; Main `syncMatch`/`enterHost`/`rematchHost` vs `syncGuest`)
    - Online tests extended — **pass** (`tests/OnlineHostTable.elm` 11, `tests/OnlineGuestTable.elm` 6; suite **204**)
    - Checks green — **pass** (re-ran `npm test` 204 PASS; `npm run build` PASS)
  - **Spec/PLAN:** modules + Effects + Broadcast/EmitAct match plan; `Local.Table` / `App.elm` / `Domain.Match` untouched; Host/Guest/Protocol stay helpers; views left for 04; Pause+Commit + deal `scheduleId`/`fxGen` extras acceptable.
  - **Authority:** Match-advancing HostTable paths go through `afterMatch`/`beginWait`/pause/resume with `Broadcast`; Main `mapHostEffects` → `broadcastHost`; presence mutates then `Commit` → `afterMatch`+Broadcast (per plan); Guest `EmitAct` only; no dual SoT.
  - **Findings:**
    - **must-fix:** none
    - **should-fix:** Host chrome `SetAuto` + no-op `AutoKick` still skips `Broadcast` (bindings/`au` wait on heartbeat); peer `DoAuto` no-op does `broadcastHost` — pre-existing SetAuto gap, asymmetric with DoAuto
    - **nit:** `HostTable.State.seq` is pass-through only (seq bump lives in `broadcastHost`); `rematch` ignores prior `Match` arg by design
  - **Verdict:** **pass**

## 4. fix
- **Do:** Resolve must-fix review findings; re-run `npm test` · `npm run build`.
- **Why:** Land acceptance-clean tree for one commit.
- **UAT:** Same as implement UAT; findings closed or explicitly deferred with reason.
- **Landed:**
  - **must-fix:** none (nothing to close).
  - **should-fix — fixed:** Host chrome `SetAuto` now mirrors peer `DoAuto`: when Host play, turn-on with no-op `AutoKick` calls `broadcastHost`; turn-off always `broadcastHost` so guests see `au` without waiting on heartbeat. (Main adapter only; HostTable AutoKick unchanged.)
  - **nits:** deferred as-is (`HostTable.State.seq` pass-through; rematch ignores prior Match by design).
  - **Checks:** `npm test` PASS (**204**) · `npm run build` PASS.
  - **Residual:** no Main-level test for SetAuto→Broadcast; covered by DoAuto-shaped control flow + suite green.

## 5. commit
- **Do:** ONE commit on `coord/elm-rebuild` for this item only; no push; no amend of others; no git config edits; no merge to main. Include PLAN landed notes + ledger row update in the same commit if dirty with the item.
- **Why:** Persist the online Table seams as a reviewable unit.
- **UAT:** `git log -1` shows the item commit; working tree clean for committed paths.
- **Landed:** `9588b69b71f3d1d5958a34c3e406c008b91c0d60` — Extract online Host/Guest Table play into deep `Online.HostTable` / `Online.GuestTable` behind begin/update+Effects. Files: `src/Online/HostTable.elm`, `src/Online/GuestTable.elm`, `tests/OnlineHostTable.elm`, `tests/OnlineGuestTable.elm`, `src/Main.elm`, tracker. 204 tests. Not pushed.
