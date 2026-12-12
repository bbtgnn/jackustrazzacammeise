# S11-docs

Docs + reference/port layout so a newcomer can find any concept. Tip at start: `d92e454`. One commit; `npm run check` green. Do NOT do S12 elm-review layer rule.

## Locked moves (MASTER-PLAN Non-Elm) — confirmed vs tip `d92e454`

| from | to | tip status |
|------|----|------------|
| `oracle/index.html` | `reference/oracle.html` | source exists; `reference/` absent |
| `LEGGIMI.txt` | `docs/LEGGIMI.md` | source exists; `docs/` absent |
| `public/js/peer-room.js` | `public/ports/peer.js` | source exists; `public/ports/` absent |
| `public/js/audio-port.js` | `public/ports/media.js` | source exists; `public/ports/` absent |
| inline settings + port attach in `public/index.html` | `public/ports/settings.js` (+ thin boot in index) | IIFE lines 31–73; scripts still `js/*.js` |

After moves: delete empty `oracle/` and `public/js/`. Keep globals `JuscPeerRoom` / `JuscAudioPort`.

## New docs

| path | contents |
|------|----------|
| `docs/ARCHITECTURE.md` | Layer map (Main→App→Page→Online→Fx/Copy→Domain; Settings/Ports leaves); Action→Match→Snapshot→Guest; JS↔Elm port contract table; oracle role |
| `docs/adr/0001-host-authoritative-snapshots.md` | Host-authored `st` |
| `docs/adr/0002-thin-js-ports.md` | JS kept to thin ports |
| `docs/adr/0003-elm-state-machines-screen.md` | the-sett/elm-state-machines for Screen |
| `docs/adr/0004-oracle-rule-truth.md` | Oracle as rule source of truth |
| `GLOSSARY.md` | + Presence, Fx, Felt, Pacing, Oracle, Regolamento, banco, tris, Route/TableDriver, HostLink/GuestLink; fix Session guidance (Presence vs Deal helpers) |
| `README.md` | brief reading guide → ARCHITECTURE; update LEGGIMI/oracle/ports paths |
| `src/Ports.elm` | header comment naming each JS counterpart |

### ARCHITECTURE.md outline (sections only)

1. Purpose / how to read this doc
2. Layer map (imports-down only)
3. Where concepts live (quick index → modules)
4. Screen / Root flow (`Main` → `App.Screen` / `Route` / `TableDriver`)
5. Match data flow: Action → Match → Snapshot → Guest
6. Online roles: Presence, HostRules, GuestMirror, Protocol, Connection
7. Presentation: Fx / Copy / Felt / Pacing / Ui
8. JS ↔ Elm port contract (table: peer / media / settings ↔ `Ports.elm` ↔ `public/ports/*`)
9. Oracle / reference role (`reference/oracle.html`)
10. Reading order (README → ARCHITECTURE → GLOSSARY → ADRs)

### ADR names / titles / status

Per domain-modeling ADR-FORMAT: `# Title` + short body; optional Status line.

| file | H1 title | Status |
|------|----------|--------|
| `docs/adr/0001-host-authoritative-snapshots.md` | Host-authoritative Snapshots | `accepted` |
| `docs/adr/0002-thin-js-ports.md` | Thin JS ports | `accepted` |
| `docs/adr/0003-elm-state-machines-screen.md` | elm-state-machines for Screen | `accepted` |
| `docs/adr/0004-oracle-rule-truth.md` | Oracle as rule source of truth | `accepted` |

### Glossary entries to add

| term | note for implement |
|------|--------------------|
| **Presence** | Online table-room record + peer/leave policy (`Online.Presence`). Was overloaded “Session”. |
| **Fx** | Pure presentation events from Match diffs (`Fx`, `Fx/*`). |
| **Felt** | Table chrome projection + view (`Page.Table.Felt`). |
| **Pacing** | Schedule / AFK / timer clock shared by Local+Host (`Page.Table.Pacing`). |
| **Oracle** | Bundled JS rule monolith at `reference/oracle.html` (parity source). |
| **Regolamento** | Prompt stage for pick/play of ranked cards (`Prompt` = `Regolamento …`). |
| **banco** | UI/copy name for the Host seat; prefer **Host** in code/docs. |
| **tris** | Cleared-center scoring event / counter (`Match.tris`); not a “round”. |
| **Route** | `App.Route` — screen transition handlers (not URL routing). |
| **TableDriver** | `App.TableDriver` — sole Root↔Table drive/view adapter. |
| **HostLink** | `App.HostLink` — host-side online wiring out of pages. |
| **GuestLink** | `App.GuestLink` — guest-side online wiring / `Outcome`. |

### Session guidance fix (wording for GLOSSARY + stale comments)

- Keep Connection’s `_Avoid_: Session`.
- Add explicit guidance: **do not use Session**. Network room state → **Presence** (`Online.Presence`, was `Online.Session` / nested session fields). Match start/shuffle helpers → **Deal** (`Domain.Deal.startMatch` / `shuffleDeck`, was Local.Session deal helpers).
- Implement cleanup of leftover “Session” wording in module docs: `src/Page/Lobby.elm` (“Session travels…”), `src/Domain/Deal.elm` (“Session LCG…” → Deal LCG).

## Port wiring (confirmed)

- `sync:public`: `mkdir -p dist/ports && cp public/index.html dist/index.html && cp public/styles.css dist/styles.css && cp public/ports/*.js dist/ports/`
- `index.html` scripts: `ports/media.js`, `ports/peer.js`, `ports/settings.js` before `elm.js`; remove inline IIFE
- `settings.js` owns: Elm init flags, `JuscPeerRoom.attachPeerPorts`, `mediaCmd` subscribe → `JuscAudioPort.handleMediaCmd`, settingsSave/Load/Loaded (`jusc-setup-v1`), pointerdown → `audioInit`
- Thin `index.html` after extract: `#app` + PeerJS CDN + three port scripts + `elm.js` only
- Keep global names `JuscPeerRoom` / `JuscAudioPort`

### Ports.elm header counterparts

| Elm | JS |
|-----|-----|
| `peerCmd` / `peerSub` | `public/ports/peer.js` (`JuscPeerRoom`) |
| `mediaCmd` | `public/ports/media.js` (`JuscAudioPort`) |
| `settingsSave` / `settingsLoad` / `settingsLoaded` | `public/ports/settings.js` |

## Link / path rewrite inventory

**Must rewrite (literal old paths) — 8 hits / 6 files:**

| file | what |
|------|------|
| `README.md` | `LEGGIMI.txt` → `docs/LEGGIMI.md`; `oracle/index.html` → `reference/oracle.html`; add ARCHITECTURE pointer |
| `LEGGIMI.txt`→`docs/LEGGIMI.md` | `oracle/index.html` → `reference/oracle.html` |
| `package.json` | `dist/js` / `public/js/*.js` → `dist/ports` / `public/ports/*.js` |
| `public/index.html` | `js/audio-port.js` / `js/peer-room.js` → `ports/media.js` / `ports/peer.js` (+ `ports/settings.js`) |
| `tests/Domain/Match/SpecialsTest.elm` | module doc `oracle/index.html` → `reference/oracle.html` |
| `tests/Domain/Match/AfkTest.elm` | module doc `oracle/index.html` → `reference/oracle.html` |

**Leave alone:** conceptual “oracle” mentions (parity comments in Match/Fx/tests) that are not file paths. `scripts/dev.mjs` only calls `sync:public` — no path edit.

## Out of scope

- S12 layer elm-review rule
- Behaviour changes to Match/online/peer protocol
- Fixing audio-port legacy `{t:…}` vs `{op:…}` (MASTER backlog)

## agent-decided

- ADR Status lines all `accepted` (recording landed architecture, not proposals).
- Path-literal comments in two Match tests get rewritten; non-path “oracle” wording stays.
- Stale “Session” module-doc strings in Lobby + Deal fixed as part of glossary Session guidance (no behaviour change).
- No redirects/symlinks for old paths — hard move + doc updates only.

## Blockers

_(none)_ — tip sources match locked table; wiring fully specified.

## 1. plan
- **Do:** Confirm locked moves vs tip; draft ARCHITECTURE outline + ADR titles/status; list glossary entries + Session fix wording; confirm settings extract + sync:public paths; note every README/LEGGIMI/oracle link to rewrite.
- **Why:** Mechanical implement must not invent layout; MASTER Non-Elm + S11 done-means are locked.
- **UAT:** none: internal — PLAN.md ready for implement.
- **Landed:** Tip `d92e454` confirmed: all five locked sources present; `docs/`, `reference/`, `public/ports/` absent. ARCHITECTURE outline (10 headings) + 4 ADR filenames/titles/`accepted`. Glossary: 12 entries + Session→Presence/Deal guidance. settings.js boundary = index IIFE L31–73; sync:public → `dist/ports` + `public/ports/*.js`. Link inventory: 8 literal hits / 6 files. agent-decided recorded; no blockers.

## 2. implement
- **Do:** Write ARCHITECTURE + 4 ADRs; expand GLOSSARY; move oracle/LEGGIMI/ports; extract settings.js; update index.html, package.json sync:public, any README/docs links; Ports.elm header; README reading guide; run `npm run check` with permissions `["all"]`.
- **Why:** Done means a newcomer can read ARCHITECTURE and find concepts; ports sync must not break build.
- **UAT:** `docs/ARCHITECTURE.md` exists; `reference/oracle.html` exists; `public/ports/{peer,media,settings}.js` exist; `npm run check` green.
- **Landed:** Created `docs/ARCHITECTURE.md` (10 sections), `docs/adr/0001`–`0004` (`accepted`), expanded `GLOSSARY.md` (+12 terms + Session→Presence/Deal). Moves: `reference/oracle.html`, `docs/LEGGIMI.md`, `public/ports/{peer,media}.js`, extracted `public/ports/settings.js`; emptied `oracle/` + `public/js/` removed. Rewrote README/LEGGIMI/package sync:public/Ports header/Match test path docs; Lobby+Deal Session wording. **Agent-decided at implement:** script order is media→peer→`elm.js`→settings (settings owns `Elm.Main.init`, so it cannot load before `elm.js` despite PLAN “ports before elm” wording). `npm run check` green (make + 242 tests + review + format).

## 3. review
- **Do:** Diff vs tip `d92e454`; verify all S11 done-means; no S12; no behaviour drift; every old path (`oracle/`, `LEGGIMI.txt`, `public/js/`) gone or redirected in docs; port script tags + sync:public consistent.
- **Why:** Catch missed links, incomplete glossary, or wrong port paths before commit.
- **UAT:** Review notes list only docs/moves + path updates (plus PLAN/ledger if touched).
- **Landed / Review outcome:** **FAIL**
  - **Done-means (MASTER S11):** mostly held — `docs/ARCHITECTURE.md` (layer map, Action→Match→Snapshot→Guest, port contract, oracle role); 4 ADRs `accepted`; glossary Presence/Fx/Felt/Pacing/Oracle/Regolamento/banco/tris (+ Route/TableDriver/HostLink/GuestLink); Session→Presence/Deal guidance; `reference/oracle.html`; `docs/LEGGIMI.md`; `public/ports/{peer,media,settings}.js`; `Ports.elm` JS counterparts; README reading guide.
  - **Leftovers:** no `oracle/`, no root `LEGGIMI.txt`, no `public/js/`.
  - **Ports:** `sync:public` → `dist/ports` + `public/ports/*.js`; index scripts media→peer→`elm.js`→settings (settings-after-elm OK / documented).
  - **No S12:** `ReviewConfig.elm` unchanged (no layer import rule).
  - **No Match/online behaviour drift:** Elm/test diffs are module-doc / path-comment only (Lobby, Deal header, Afk/Specials oracle path, Ports header).
  - **ARCHITECTURE spot-check:** matches `src/` (App: Screen/Route/TableDriver/HostLink/GuestLink/Env; Online: Presence/HostRules/GuestMirror/Protocol/Connection/Snapshot/FxWire; Page.Table + Felt/* / Pacing; Fx/Copy/Domain/Deal; Settings/Ports leaves).
  - **Must-fix:**
    1. `src/Domain/Deal.elm` L53 `shuffleDeck` doc still says `Session LCG:` — rewrite to `Deal LCG:` (PLAN Session guidance / agent-decided; module header was fixed, function doc was not).
  - **Nice-to-fix / notes:** Unrelated dirty `.scratch/structure/S10-tests-mirror/PLAN.md` — exclude from S11 commit. Untracked `docs/ARCHITECTURE.md`, `docs/adr/*`, `public/ports/settings.js` must be added at commit. No other old-path literals found under README/docs/src/tests/package/public.

## 4. fix
- **Do:** Apply review findings until `npm run check` is green and done-means hold; leave tree clean if nothing to fix.
- **Why:** Land one correct commit.
- **UAT:** `npm run check` green; no leftover `public/js/` or `oracle/` or root `LEGGIMI.txt`.
- **Landed / Fix outcome:** **PASS** — `src/Domain/Deal.elm` `shuffleDeck` doc: `Session LCG:` → `Deal LCG:` (review must-fix). `npm run check` green (make, 242 tests, review, format). Done-means unchanged; S10-tests-mirror PLAN untouched.

## 5. commit
- **Do:** One commit of docs + moves + path updates (+ PLAN step outcomes); message focuses on why (map for newcomers); no push, no amend, no `--no-verify`, no git config.
- **Why:** Caller requires one commit for S11.
- **UAT:** `git log -1` shows the S11 commit; branch not pushed by this item.
