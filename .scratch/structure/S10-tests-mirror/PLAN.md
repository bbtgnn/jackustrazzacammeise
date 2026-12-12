# S10-tests-mirror

Mirror `tests/` to `src/` with a **Test** suffix so elm-test does not clash with `src` modules. Prefer `git mv`; update `module` declarations to match paths. One commit; `npm run check` green (242+). No S11/S12 docs or layer rules.

## Target map (locked)

22 files under `tests/**/*.elm`; every row is a real file. No orphans. No invented modules (no `FxWire` test).

| from | to | module | note |
|------|----|--------|------|
| `MatchCore.elm` | `Domain/Match/CoreTest.elm` | `Domain.Match.CoreTest` | suite name; no `src/Domain/Match/Core.elm` |
| `MatchSpecials.elm` | `Domain/Match/SpecialsTest.elm` | `Domain.Match.SpecialsTest` | suite name; no `Specials.elm` |
| `MatchAfk.elm` | `Domain/Match/AfkTest.elm` | `Domain.Match.AfkTest` | suite name; no `Afk.elm` |
| `DealTest.elm` | `Domain/DealTest.elm` | `Domain.DealTest` | |
| `FxTest.elm` | `FxTest.elm` (stay) | `FxTest` | mirrors `src/Fx.elm` (+ Timing/Media/Overlay) |
| `CopyTest.elm` | `CopyTest.elm` (stay) | `CopyTest` | |
| `SettingsTest.elm` | `SettingsTest.elm` (stay) | `SettingsTest` | |
| `UiTest.elm` | `Ui/DialogTest.elm` | `Ui.DialogTest` | **agent-decided:** Dialog+Focus; no `src/Ui.elm` |
| `PacingTest.elm` | `Page/Table/PacingTest.elm` | `Page.Table.PacingTest` | |
| `OnlineConnection.elm` | `Online/ConnectionTest.elm` | `Online.ConnectionTest` | |
| `OnlineProtocol.elm` | `Online/ProtocolTest.elm` | `Online.ProtocolTest` | |
| `OnlineSnapshot.elm` | `Online/SnapshotTest.elm` | `Online.SnapshotTest` | |
| `OnlineHost.elm` | `Online/HostRulesTest.elm` | `Online.HostRulesTest` | src `Online.HostRules` |
| `OnlineGuest.elm` | `Online/GuestMirrorTest.elm` | `Online.GuestMirrorTest` | src `Online.GuestMirror` |
| `PresencePeerTest.elm` | `Online/PresenceTest.elm` | `Online.PresenceTest` | |
| `LocalTable.elm` | `Page/Table/LocalTest.elm` | `Page.Table.LocalTest` | |
| `OnlineHostTable.elm` | `Page/Table/HostTest.elm` | `Page.Table.HostTest` | |
| `OnlineGuestTable.elm` | `Page/Table/GuestTest.elm` | `Page.Table.GuestTest` | |
| `PageLobby.elm` | `Page/LobbyTest.elm` | `Page.LobbyTest` | |
| `PageSetup.elm` | `Page/SetupTest.elm` | `Page.SetupTest` | |
| `AppFsm.elm` | `App/ScreenTest.elm` | `App.ScreenTest` | MASTER-PLAN |
| `MainSmoke.elm` | `MainTest.elm` | `MainTest` | MASTER-PLAN |

Cross-test imports: **none**. Tests import only `src` + `Expect`/`Test` (+ Html Query/Selector). `AppFsm` aliases `Page.Table.Local as LocalTable` (src), not the test module — rename of `LocalTable.elm` does not require import rewrites across tests; only each file’s own `module` line.

elm-test discovery: `elm.json` lists `"src"` only; `elm-test` (npm script `test`) auto-adds `tests/` and walks nested `*.elm` recursively. **No elm.json change.**

## Plan outcome

- Locked map OK for all **22** current test files; draft destinations unchanged.
- Corrections vs draft: none (only notes + agent-decided column added).
- **agent-decided:** `UiTest` → `Ui/DialogTest` (tests `Ui.Dialog` + `Ui.Focus`; no flat `Ui.elm`).
- Blockers: none.

## 1. plan
- **Do:** Lock the target map above against current `tests/` + `src/`; note any cross-test imports that need module renames; confirm elm-test discovers nested `tests/**/*.elm` with no elm.json change.
- **Why:** Wrong paths or missed import rewrites fail the move; clash with src module names must stay impossible.
- **UAT:** PLAN.md map matches every file under `tests/`; no orphan tests; no invented modules.

## 2. implement
- **Do:** `git mv` each file into the locked path; set `module … exposing (tests)` to the new dotted name; fix any `import` of old test modules; run `npm run check`.
- **Why:** Done means every test is `tests/<src path>Test.elm` with matching module names.
- **UAT:** `find tests -name '*.elm'` shows only mirrored paths; `npm run check` reports 242+ passing.

## 3. review
- **Do:** Diff vs tip `43b7815`; verify map completeness, Test-suffix rule, no src behaviour changes, no S11/S12 docs, module↔path consistency.
- **Why:** Catch missed flat files, wrong Online/Page destinations, or accidental non-test edits.
- **UAT:** Review notes list only test-tree moves/renames (plus PLAN/ledger if touched).

## 4. fix
- **Do:** Apply review findings until `npm run check` is green and map is complete; leave tree clean if nothing to fix.
- **Why:** Land one correct commit.
- **UAT:** `npm run check` green; no leftover `tests/*.elm` that belong in folders.

## 5. commit
- **Do:** One commit of the mirror (and PLAN step outcomes); message focuses on why (elm-test clash + mirror); no push, no amend, no `--no-verify`, no git config.
- **Why:** Caller requires one commit for S10.
- **UAT:** `git log -1` shows the S10 commit; `git status` clean for test moves; branch not pushed by this item.

## Implement outcome

- **Moved:** 19 files via `git mv` into mirrored nested paths; 3 stayed (`FxTest`, `CopyTest`, `SettingsTest`).
- **Modules:** All 19 moved files updated to map module names; stay files already matched.
- **`npm run check`:** PASS — make OK, **242** tests passed, elm-review clean, format:check OK.
- **Hiccups:** none. No cross-test import rewrites needed. Not committed (caller).

## Review outcome

- **Verdict:** PASS
- **Diff vs `43b7815` / HEAD:** 19 `git mv` renames + matching `module` line updates only; 3 stay files untouched (`FxTest`, `CopyTest`, `SettingsTest`). No `src/` behaviour changes. No S11 ARCHITECTURE / S12 layer-rule work.
- **Map / modules:** All **22** `tests/**/*.elm` match the locked map; every `module Path.With.TestSuffix` matches file path (AppFsm→`App.ScreenTest`, MainSmoke→`MainTest`, etc.).
- **Leftovers:** None of the old flat names remain (`AppFsm`, `MainSmoke`, `MatchCore`, `LocalTable`, `OnlineHost`, flat `PresencePeerTest`, …). Flat stay files are intentional (`CopyTest`, `FxTest`, `SettingsTest`, `MainTest`).
- **Spot-check:** `App/ScreenTest`, `Online/HostRulesTest`, `Page/Table/LocalTest`, `Ui/DialogTest`, `Domain/DealTest` — module lines and imports OK.
- **Must-fix:** none.
- **Nits:** renames are staged; module-line edits still unstaged — stage both before the S10 commit.
- **`npm run check` (re-run):** PASS — make OK, **242** passed, elm-review clean, format:check OK.
- **Blockers:** none.

## Fix outcome

- **Staged:** 19 renames + matching module-line edits together (was R100 + unstaged M; now single rename+content staging). Stay files (`CopyTest`, `FxTest`, `SettingsTest`) unchanged / already correct.
- **PLAN.md:** Fix outcome appended. Path is under gitignored `.scratch/` — force-added (`git add -f`) so it can ship with the S10 commit.
- **`npm run check`:** PASS — make OK, **242** tests passed, elm-review clean, format:check OK.
- **Unstaged outside S10:** none in this worktree at fix time (no unrelated paths staged).
- **Blockers:** none. Not committed (caller).

## Commit outcome

- Will be recorded by coordinator (SHA returned from commit step).
