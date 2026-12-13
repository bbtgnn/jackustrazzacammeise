# Architecture

Map of the Elm rebuild so a newcomer can find where any concept lives. Behaviour details belong in modules and tests; this doc is the layer and flow guide.

## 1. Purpose / how to read this doc

Start here when you need “where does X live?”. Use [GLOSSARY.md](../GLOSSARY.md) for domain words, [docs/adr/](adr/) for hard-to-reverse choices, and [reference/oracle.html](../reference/oracle.html) when parity with the legacy rule monolith matters.

## 2. Layer map (imports-down only)

Each layer imports only layers below it. Enforced by the custom `NoLayerViolation` elm-review rule (wired in `review/src/ReviewConfig.elm`).

```
Main.elm                      entry; Browser.element only
    App/        wiring        Screen, Route, TableDriver, HostLink, GuestLink, Env
    Page/       screen TEA    Setup, Lobby, Over, Table/{Local,Host,Guest,AuthoritativePlay,Pacing}, Table/Felt (+ Felt/*)
    Online/     network+roles Protocol, Connection, Presence, HostRules, GuestMirror, Snapshot, FxWire
    Fx/ Copy Ui presentation  Fx (+ Fx/Timing, Media, Overlay) · Copy · Ui/{Dialog,Focus,Seg,…}
    Domain/     pure rules    Match (+ Match/*), Card, Rng, Deal
    Settings.elm  Ports.elm   leaves (settings codec; JS port surface)
```

Rule of thumb: if `Online/*` imports it, it lives at or below `Fx/`/`Copy`/`Ui`; if only table pages use it, it lives in `Page/Table/`.

Hard forbids (also what the review rule checks): `Page` must not import `App`; `Online` must not import `Page` or `App`; `Fx`/`Copy`/`Ui` must not import `Page`/`App`/`Online`; `Domain` may import only `Domain.*` and Elm packages (not Settings/Ports or anything above).

## 3. Where concepts live (quick index)

| Concept | Module(s) |
|---------|-----------|
| Outer screen FSM | `App.Screen` |
| Screen transitions | `App.Route` |
| Root↔Table (TablePlay seam) | `App.TableDriver` |
| Host / Guest online I/O | `App.HostLink`, `App.GuestLink` |
| Setup / Lobby / Over | `Page.Setup`, `Page.Lobby`, `Page.Over` |
| Local / Host / Guest table TEA | `Page.Table.Local`, `.Host`, `.Guest` |
| Felt chrome + view | `Page.Table.Felt` (+ `Felt/*`) |
| Authoritative Local/Host play (Msg→Outcome) | `Page.Table.AuthoritativePlay` |
| Schedule / AFK / timer clock | `Page.Table.Pacing` |
| Table room + peer/leave policy | `Online.Presence` |
| Wire protocol (`st` / `act`) | `Online.Protocol` |
| Host-authored `st` projection | `Online.Snapshot` |
| Host / Guest role helpers | `Online.HostRules`, `Online.GuestMirror` |
| Connection lifecycle | `Online.Connection` |
| Match engine | `Domain.Match` (+ `Domain.Match.*`) |
| Deal / shuffle | `Domain.Deal` |
| Presentation events | `Fx`, `Fx.*` |
| Italian copy | `Copy` |
| Settings persistence codec | `Settings` |
| JS ports | `Ports` ↔ `public/ports/*` |
| Rule oracle | `reference/oracle.html` |

## 4. Screen / Root flow

`Main` is a thin `Browser.element`: flags → `Env`, subscriptions from ports, `update`/`view` delegated into `App.Screen`.

- **Screen** (`App.Screen`): phantom-tagged outer lifecycle — Setup ⇄ Lobby → Table → Over (quit back to Setup).
- **Route** (`App.Route`): Screen.step + port/apply batch for transitions (not URL routing). Begin/rematch/enter recipes live on page Intent/Out.
- **TableDriver** (`App.TableDriver`): sole Root↔Table adapter — one TablePlay-shaped `drive`/`apply`/`view` + `setAuto`.
- **HostLink** / **GuestLink**: host- and guest-side online peer/leave/heartbeat wiring; page modules own Match begin/rematch Intents.

## 5. Match data flow: Action → Match → Snapshot → Guest

1. **Action** — intent into the Match engine (local UI or Guest `act` on the wire).
2. **Match** — pure engine in `Domain.Match` (deal, play/claim, specials, AFK/CPU). Host and Local apply Actions; Guests do not run the engine for authority.
3. **Snapshot** — Host projects Match + table chrome via `Online.Snapshot` and broadcasts `st` (`Online.Protocol`).
4. **Guest** — `Online.GuestMirror` applies Host `st` (seq/e dedupe); `Page.Table.Guest` / Felt render the mirrored view and send Actions up to the Host.

Local play skips Snapshot/wire: Actions update Match in-process and Felt projects from Match directly.

## 6. Online roles

| Module | Role |
|--------|------|
| `Online.Presence` | Table-room record + peer/leave policy (was overloaded “Session”) |
| `Online.HostRules` | Host-authoritative table helpers (begin, rematch, leave closed-`st`) |
| `Online.GuestMirror` | Guest mirror of Host Snapshots |
| `Online.Protocol` | Encode/decode of wire envelopes (`st`, `act`, presence, leave) |
| `Online.Connection` | Network lifecycle of a Seat at a Table |
| `Online.FxWire` | FX events onto the wire when Host broadcasts |

## 7. Presentation: Fx / Copy / Felt / Pacing / Ui

- **Fx** — pure events from Match before→after diffs (`Fx`, `Fx/Timing`, `Fx/Media`, `Fx/Overlay`); media goes out via `Ports.mediaCmd`.
- **Copy** — Italian / presentation strings (seat names, claim banners, AFK logs).
- **Felt** — one projected chrome State + view shared by Local / Host / Guest (`Page.Table.Felt`).
- **AuthoritativePlay** — shared Local/Host play loop (`Msg` → `Pacing.Outcome`); Host alone wraps Broadcast / online.
- **Pacing** — schedule / AFK / timer clock shared by Local + Host (`Page.Table.Pacing`).
- **Ui** — reusable view helpers (Dialog, Focus, Seg, Countdown, Motion, FxView).

## 8. JS ↔ Elm port contract

Thin JS under `public/ports/`; Elm owns policy. Globals stay `JuscPeerRoom` / `JuscAudioPort`.

| Concern | Elm (`Ports.elm`) | JS |
|---------|-------------------|-----|
| Peer / Table wire | `peerCmd` / `peerSub` | `public/ports/peer.js` (`JuscPeerRoom`) |
| Sound / vibrate | `mediaCmd` | `public/ports/media.js` (`JuscAudioPort`) |
| Settings localStorage | `settingsSave` / `settingsLoad` / `settingsLoaded` | `public/ports/settings.js` |

Boot (`public/index.html`): PeerJS CDN → `ports/media.js` → `ports/peer.js` → `elm.js` → `ports/settings.js`. `settings.js` inits Elm (so it loads after `elm.js`), attaches peer ports, wires media/settings, and arms `audioInit` on first pointerdown.

`npm run sync:public` copies `public/index.html`, `styles.css`, and `public/ports/*.js` into `dist/`.

## 9. Oracle / reference role

[`reference/oracle.html`](../reference/oracle.html) is the bundled JS rule monolith — parity source of truth for Match quirks, AFK windows, deck composition, and golden tests. Elm Domain aims to match it; it is not runtime code for the Elm app.

## 10. Layer enforcement (elm-review)

`NoLayerViolation` (`review/src/NoLayerViolation.elm`) fails CI on forbidden cross-layer imports in `src/`. Run `npm run review` (or `npm run check`). Test modules are not constrained by this rule.

## 11. Reading order

1. [README.md](../README.md) — how to run locally
2. This file — layers and flows
3. [GLOSSARY.md](../GLOSSARY.md) — domain language
4. [docs/adr/](adr/) — architectural decisions
5. [READING-GUIDE.md](READING-GUIDE.md) — bottom-up, file-by-file tour for Elm newcomers
6. Module docs + tests under `src/` / `tests/` for behaviour
