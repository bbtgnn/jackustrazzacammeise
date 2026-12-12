# 05-peer-thin

## 1. plan
- **Do:** Inventory `public/js/peer-room.js` (~368 LOC) vs Elm `Online.*` / Main / Ports; decide which JS policy moves into `Online.Connection` / Host / Guest / App vs stays as transport (join/leave/presence/emit + event fan-in); keep named presets / audio in `audio-port.js`; document JS→Elm moves and any intentional peerCmd/peerSub adaptations.
- **Why:** PeerRoom still owns room/presence/policy beyond wire; after 01–04 Online modules exist to absorb it without re-fattening the audio shell.
- **UAT:** none: internal
- **Seams (agent-decided):**
  1. **Keep — PeerRoom transport core** (`public/js/peer-room.js` `PeerRoom.join` + thin `attachPeerPorts`): PeerJS create/connect/destroy, ICE, `jusc-ucs-` PREFIX, host/guest data-channel topology, wire envelopes (`t: peers|pres|ev`), `emit`/`on`/`presence`/`leave`/`peers`/`onPeers`, peerCmd fan-out (join/leave/presence/emit), peerSub fan-in (joined/error/peers/st/act/left), host relay rule (**do not** rebroadcast `act` to other peers — host-authoritative topology), error codes (`taken`/`nohost`/`network`), reconnect-on-disconnect. Misses: post-join presence/Hi, host-closed leave, host-gone debounce (→ Elm).
  2. **Primary — Main Conn adapter** (`src/Main.elm` join / `handlePeerMsg` / `leaveOnline` / subscriptions): after `Joined`, publish presence + Guest `Hi`; on Host leave, emit closed `st` then `leave`; own host-absence debounce from `PeersChanged` → `HostDeparted`. Misses: Match/Snapshot play (already HostTable/GuestTable); view chrome (04).
  3. **Keep — `Online.Connection`** codecs + FSM (`encodeJoin`/`encodeLeave`/`encodePresence`/`decodePeerEvent`, phantom Idle→…→HostGone): already decodes `host-gone`/`st.closed`; `encodePresence` exists but unused from Main (JS injects today). Extend only if a tiny pure helper helps (`hostPresent` / name trim) — do not re-home PeerJS.
  4. **Keep — `Online.Host` / `Online.Guest` / `Online.Protocol`:** `encodeEmitSt` / `encodeEmitAct` / `Protocol.Hi` / closed Snapshot encode already land the moved emits; optional thin `Host.encodeClosedSt` if Main should not build `{closed:1}` inline. Misses: transport.
  5. **Keep — `audio-port.js`:** media unlock/SFX/buzz only; **do not** attach peer ports or absorb PeerRoom leftovers. `index.html` keeps separate `peer-room.js` + `JuscPeerRoom.attachPeerPorts(app)`.
- **Landed (planner decisions — implement follows):**
  - **Inventory (transport vs policy in peer-room.js):**
    | Region | LOC-ish | Class | Disposition |
    |---|---|---|---|
    | `PeerRoom.join` PeerJS + peers/pres/ev routing | ~1–248 | transport | **stay JS** |
    | `attachPeerPorts` join/leave/presence/emit + clearRoom | ~shell | transport | **stay JS** (thin) |
    | `wireRoom` initial `presence({name,role,t})` | ~327 | policy | **→ Elm** Main on `Joined` via `Conn.encodePresence` |
    | Guest `emit("act",{k:"hi"})` on join | ~328–330 | policy | **→ Elm** Main Guest `Joined` via `Guest.encodeEmitAct Protocol.Hi` |
    | Host leave `emit("st",{closed:1})` before clear | ~350–353 | policy | **→ Elm** `leaveOnline` Host: closed `st` then `Conn.encodeLeave` |
    | Guest host-gone 5s debounce + `t:"host-gone"` | ~296–311 + timers | policy | **→ Elm** PeersChanged / host visibility + `Process.sleep` 5s → `HostDeparted` |
    | Name `slice(0,12)` in join handler | ~341 | policy/sanitize | **→ Elm** at encodeJoin / name boundary; JS pass-through |
    | Host `act` non-rebroadcast | ~127 | transport topology | **stay JS** |
  - **JS→Elm move list (implement):**
    1. **Post-join presence** — `Main` `Joined` → `Ports.peerCmd (Conn.encodePresence name role now)`; remove JS `r.presence(...)` from `wireRoom`.
    2. **Guest Hi** — same `Joined` Guest branch → `Ports.peerCmd (Guest.encodeEmitAct Protocol.Hi)`; remove JS `r.emit("act",{k:"hi"})`.
    3. **Host closed on leave** — `leaveOnline` when Host → `Ports.peerCmd` closed `st` (`Host.encodeEmitSt` on `{ empty \| closed = True }` or tiny `Host.encodeClosedSt`) **then** `Conn.encodeLeave`; remove JS host leave `emit("st",{closed:1})` / `roomRole`.
    4. **Host-gone debounce** — Elm owns 5s absence after peer list loses host (`role=="host" && not sameTab`); fire `Conn.step HostDeparted` (reuse `guestTableClosed`); strip JS `hostGoneTimer` / `hostPeerId` / `peerSend host-gone`. Keep `decodePeerEvent "host-gone"` as inert compat (no Elm adapter churn).
  - **Port contract (agent-decided): byte-stable** for `peerCmd` `{op: join\|leave\|presence\|emit}` and `peerSub` `{t: joined\|error\|peers\|st\|act\|left}`. **Intentional adaptation:** JS stops emitting `host-gone` (Elm-derived); decoder retained. No version bump / dual codecs. Ports.elm comment may note host-gone optional/compat.
  - **Line-count target (agent-decided):** `peer-room.js` 368 → **≤ ~280** (stretch ≤250 if shell collapses cleanly). Success = policy out + transport-only shell, not exact LOC. `audio-port.js` unchanged (~203).
  - **TDD (agent-decided):** extend `tests/OnlineConnection.elm` (encodePresence shape; optional host-present pure helper). No new JS test harness. Rely on existing Online Host/Guest/Connection suite + manual Host/Guest connect smoke if feasible. `npm test` · `npm run build`.
  - **Files:** thin `public/js/peer-room.js`; wire `src/Main.elm` (Joined / leaveOnline / host-gone sub); tiny helpers only in `Online.Connection` / `Online.Host` if needed; **do not** edit `audio-port.js`; Protocol/Guest codecs already sufficient for Hi + closed.
  - **Constraints:** host-authoritative st/act; Connection FSM phantom tags stay; Pages = JS on `main`; Elm local; preserve elm-watch / `npm run dev`; tip `b961d54`; no behaviour change beyond moving policy SoT into Elm.
  - **agent-decided summary:** (1) PeerRoom stays PeerJS transport + stable peerCmd/Sub fan-in; (2) move presence / Guest Hi / Host closed-leave / host-gone debounce JS→Elm Main+Conn; (3) port bytes stable except JS drops `host-gone` emit; (4) ≤~280 LOC peer-room; (5) never fatten audio-port; (6) reuse existing encodePresence / Hi / closed Snapshot codecs.

## 2. implement
- **Do:** Thin PeerRoom to transport-only per plan; push remaining policy into `Online.*` / App; adapt Elm port decode/encode if contract changes intentionally; do not re-fatten `audio-port.js`. Run `npm test` · `npm run build` (full permissions for elm-test socks) before returning. Document in PLAN what moved JS→Elm.
- **Why:** Acceptance requires thinner PeerRoom JS, stable or intentionally adapted port contract, Online connection tests green.
- **UAT:** `npm test` and `npm run build` green; Host/Guest still connect (manual if feasible); peer-room LOC down; PLAN lists JS→Elm moves.
- **Landed:**
  - **Files changed:** `public/js/peer-room.js`; `src/Main.elm` (Joined presence+Hi, leaveOnline closed st, host-gone debounce via `syncHostWatch`); `src/Online/Connection.elm` (`hostPresent`, `trimDisplayName`, encode trim); `src/Online/Host.elm` (`encodeClosedSt`); `src/Ports.elm` (comment); `tests/OnlineConnection.elm` (encodePresence + hostPresent). `audio-port.js` untouched.
  - **JS→Elm moves done:**
    1. Post-join presence → Elm `PublishPresence` / `Conn.encodePresence` on `Joined` (JS `wireRoom` no longer auto-presence).
    2. Guest Hi → Elm `Guest.encodeEmitAct Protocol.Hi` on Guest `Joined`.
    3. Host leave closed `st` → Elm `Host.encodeClosedSt` then `Conn.encodeLeave` in `leaveOnline` (JS leave is clear+`left` only).
    4. 5s host-gone → Elm `syncHostWatch` / `HostGoneCheck` from PeersChanged (`Conn.hostPresent`); JS drops `host-gone` emit/timers/`roomRole`.
    5. Name trim → `Conn.trimDisplayName` at `encodeJoin` / `encodePresence`; JS join name pass-through (unused by transport).
  - **peer-room LOC:** 368 → **340** (transport `PeerRoom.join` ~248 dominates; policy shell collapsed; ≤~280 missed — see deviations).
  - **Port contract:** byte-stable `peerCmd` join/leave/presence/emit + `peerSub` joined/error/peers/st/act/left. JS no longer emits `host-gone`; Elm `decodePeerEvent "host-gone"` retained (compat). No version bump.
  - **Checks:** `npm test` 206 passed; `npm run build` Success.
  - **Deviations:** LOC target ≤~280 not met (340); PeerJS join body unchanged. No manual Host/Guest UAT this step.

## 3. review
- **Do:** Review vs issue acceptance (PeerRoom thinner + documented moves; port contract stable/adapted; Online tests; no audio-port fatten; host-authoritative st/act preserved; elm-watch DX).
- **Why:** Catch incomplete thin or policy left in JS / leaked into audio-port before commit.
- **UAT:** Review notes list pass/fail per acceptance checkbox.
- **Landed:**
  - **Acceptance:**
    - [x] PeerRoom JS thinner; JS→Elm moves documented (implement §2 + this review)
    - [x] Port contract `peerCmd`/`peerSub` byte-stable; JS drops `host-gone` emit (intentional); Elm decode retained
    - [x] Online connection tests green (`npm test` 206 passed)
    - [x] Checks green (`npm run build` Success)
    - [x] `audio-port.js` untouched (203 LOC; no peer attach)
    - [x] Host-authoritative topology preserved (`onHostData`: `act` not rebroadcast)
  - **Verified moves (policy out of JS, Elm owns):**
    1. Post-join presence → `PublishPresence` / `Conn.encodePresence` on `Joined` (JS `wireRoom` fan-in only)
    2. Guest Hi → `Guest.encodeEmitAct Protocol.Hi` on Guest `Joined`
    3. Host closed leave → `Host.encodeClosedSt` then `Conn.encodeLeave` in `leaveOnline` (JS leave = clear+`left`)
    4. 5s host-gone → `syncHostWatch` / `HostGoneCheck` + `Conn.hostPresent` (no JS timers/`host-gone` emit)
    5. Name trim → `Conn.trimDisplayName` at encode; JS join name unused pass-through
  - **Findings:**
    - **must-fix:** none
    - **should-fix:** (1) `leaveOnline` uses `Cmd.batch` for closed `st` then `leave` — port order is de-facto stable but not formally guaranteed; prefer sequenced Task/cmd if closed-before-clear must be hard. (2) Guest `Hi` fires in the same update as `Joined` while presence waits on `Time.now` — inverts old JS order (presence→Hi); brief nameless peer possible; chain presence then Hi if lobby UX cares.
    - **nit:** ≤280 LOC stretch missed (340); leftover is almost entirely `PeerRoom.join` transport (~248). Optional later collapse only if join body is extracted/minified — not a thinness defect.
  - **LOC judgment:** **acceptable / not must-fix.** Plan success criterion was policy-out + transport-only shell, not exact LOC; shell already collapsed; further cut needs join-core rewrite outside this item’s seams.
  - **Verdict:** **pass**

## 4. fix
- **Do:** Resolve must-fix review findings; re-run `npm test` · `npm run build`.
- **Why:** Land acceptance-clean tree for one commit.
- **UAT:** Same as implement UAT; findings closed or explicitly deferred with reason.
- **Landed:**
  - **Should-fix (review §3):**
    1. Host `leaveOnline` — `Host.encodeClosedSt` port cmd, then `Task.perform` → `PeerLeaveAfterClosed` → `Conn.encodeLeave` (no paired `leave` in same `Cmd.batch` as closed `st`).
    2. Post-join order — `Joined` only schedules `PublishPresence`; presence port then `Task.perform` → `GuestHiAfterPresence` → Guest `Protocol.Hi` (restores presence-before-Hi).
  - **Deferred:** ≤~280 LOC peer-room (340); manual Host/Guest UAT.
  - **Files:** `src/Main.elm` only (`GuestHiAfterPresence`, `PeerLeaveAfterClosed` msgs).
  - **Checks:** `npm test` 206 passed; `npm run build` Success.
  - **Blockers:** none.

## 5. commit
- **Do:** ONE commit on `coord/elm-rebuild` for this item only; no push; no amend of others; no git config edits; no merge to main. Include PLAN landed notes + ledger row update in the same commit if dirty with the item.
- **Why:** Persist PeerRoom thin as a reviewable unit.
- **UAT:** `git log -1` shows the item commit; working tree clean for committed paths.
- **Landed:** `721513d` — Thin PeerRoom to transport-only and move room policy (presence, Guest Hi, Host closed-leave, host-gone debounce) into Elm `Online.*` / Main. Files: `public/js/peer-room.js`, `src/Main.elm`, `src/Online/Connection.elm`, `src/Online/Host.elm`, `src/Ports.elm`, `tests/OnlineConnection.elm`, tracker. peer-room 368→340; 206 tests. Not pushed.
