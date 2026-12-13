# Reading guide (bottom-up)

A tour of every module under `src/` for someone new to Elm who wants to understand this codebase. It goes **leaves first, `Main` last**: each chapter only depends on chapters above it, so you never meet a type you haven't seen yet.

## 1. How to use this guide

- Read the Elm primer (§2) once, then work through chapters 3–9 in order. Each chapter says what the group is for, what it may import, then gives one short entry per file and the matching tests.
- For each file, open the module header first: the `exposing (...)` list is its public API and the `{-| ... -}` doc comment says what it owns. Then read the types, then the functions named in the entry.
- The tests under `tests/` mirror `src/` with a `Test` suffix and are often the quickest way to see a module in use.
- When you know the pieces, follow one of the reading paths in §10 to see them work together.

This guide doesn't repeat the other docs; keep them open alongside:

- [GLOSSARY.md](../GLOSSARY.md): domain words (Match, Seat, Table, Host, Guest, Snapshot, …).
- [ARCHITECTURE.md](ARCHITECTURE.md): the layer map, the concept index and the Match → Snapshot → Guest flow.
- [adr/](adr/): [0001](adr/0001-host-authoritative-snapshots.md) host-authoritative Snapshots, [0002](adr/0002-thin-js-ports.md) thin JS ports, [0003](adr/0003-elm-state-machines-screen.md) state machines for Screen, [0004](adr/0004-oracle-rule-truth.md) the oracle as rule source of truth.

## 2. Elm primer (only what this repo uses)

**The Elm Architecture (TEA).** A component is a `Model` (state), a `Msg` (events), `update : Msg -> Model -> ( Model, Cmd Msg )` and `view : Model -> Html Msg`. The runtime calls `update` for each `Msg` and redraws with `view`.

The plain shape is in [`Main`](../src/Main.elm), which wires `init`/`update`/`view`/`subscriptions` into `Browser.element`. The smallest page is [`Page.Setup`](../src/Page/Setup.elm); note that its `update` takes an extra context record (`{ seed : Int }`) and returns an `Intent` instead of a `Cmd` (see "Child-to-parent results" below). Pages nest: `Main.Msg` wraps child messages (`SetupMsg Setup.Msg`, `TableMsg TableDriver.Msg`, …), most page `view`s take the wrapper as an argument (`Setup.view SetupMsg setup0`), and `Sub.map`/`Cmd.map` wrap subscriptions and commands.

**`Cmd` and `Sub`.** Elm code is pure; side effects are values handed to the runtime. A `Cmd` is "do this once" (`Main.init` batches `Ports.settingsLoad ()` and `Task.perform GotSeed Time.now`). A `Sub` is "tell me whenever" (`Main.subscriptions`; `Page.Table.Pacing.subscriptions` uses `Browser.Events.onAnimationFrameDelta` plus `Time.every 100`).

**Effects as data (a repo idiom).** Table pages split `update` in two: a pure `step : Msg -> Config -> Model -> ( Model, List Effect )` and an `effectsToCmd` that turns each `Effect` into a real `Cmd` (Host's version also returns an updated Model, because broadcasting bumps the Snapshot sequence number). Tests call `step` and inspect the effect list without running anything. See `step`/`effectsToCmd` in [`Page.Table.Local`](../src/Page/Table/Local.elm) and [`Page.Table.Host`](../src/Page/Table/Host.elm).

**Child-to-parent results (another idiom).** A page can't change the screen itself, so its `update` returns an extra value that the parent interprets: `Page.Setup.update` returns `( Model, Intent )`, `Page.Lobby.update` returns `( Model, Cmd Msg, Intent )`, `Page.Over.update` returns `( Model, Cmd Msg, Out )`. [`App.Route`](../src/App/Route.elm) pattern-matches these (`handleSetup`, `handleLobby`, `handleOver`).

**Ports.** The only way to talk to JavaScript. They are declared in one `port module`, [`Ports`](../src/Ports.elm): outgoing ports have type `Encode.Value -> Cmd msg` (`peerCmd`, `mediaCmd`, `settingsSave`), except `settingsLoad : () -> Cmd msg`, which carries no data and only asks JS to answer on `settingsLoaded`. Incoming ones have type `(Encode.Value -> msg) -> Sub msg` (`peerSub`, `settingsLoaded`). Everything crossing is JSON, so Elm decodes on arrival (`Settings.decoder`, `Online.Connection.decodePeerEvent`). The JS side is §11.

**Chrome.** In this guide (and in names like `MatchChrome`), "chrome" means the table UI state around the Match that isn't part of the rules: time left, log, FX overlays, pause/menu flags, AFK countdown.

**Opaque types vs aliases.** A module that exposes `Screen` (without `(..)`) hides the constructors: outsiders can only use the functions it exposes. [`App.Screen`](../src/App/Screen.elm) (`Screen`) and [`Online.Connection`](../src/Online/Connection.elm) (`Connection`) are opaque.

A `type alias` is just a name for a record, so every field is visible: `Settings.Settings`, `Page.Table.Pacing.State`, `Page.Table.Felt.State`. Note that `Domain.Match.Match` is an alias too (of the record in `Domain.Match.Internal`), not opaque: callers are meant to use the getters (`seats`, `mode`, `phase`, …), but [`Domain.Deal.startMatch`](../src/Domain/Deal.elm) does update `seats` directly.

**Phantom types (`the-sett/elm-state-machines`).** The package's `StateMachine` module provides `State tags model`: a wrapper around `model` whose first parameter `tags` is a record of `Allowed` fields that exists only in the type ("phantom"). This repo uses it to write down which states may follow which:

- `App.Screen.Screen`: `Setup (State { lobby : Allowed, table : Allowed } Setup.Model)`, `Lobby (...)`, `Table (...)`, `Over (...)`.
- `Online.Connection.Connection`: `Idle`, `Joining`, `Lobby`, `InMatch`, `Left`, `HostGone`, each with its own tags.
- `Domain.Match.Internal.EngineMode` (internal): `Free`, `AtPrompt`, `AtJack`, `AtTimer`.

`untag` gets the model out; `map` updates it (used in `Connection.step`). Two things to know:

- **How transitions are written.** `Connection` does all its transitions in one `step : Event -> Connection -> Maybe Connection` (plus `idle`, the starting value). `Screen` mostly does too, but `setup` builds the first screen, `withTable` falls back to `putPlay`, and `mapLobby`/`mapOver` rewrap a state in place; all of them build `State` values directly. Any pair `step` doesn't list returns `Nothing` at runtime. The Domain phase modules build `EngineMode` values directly too.
- **What is actually checked.** The compiler would only reject an illegal transition if a function demanded a tag, e.g. `State { a | lobby : Allowed } m -> ...`, and this code has none. So the tags are precise documentation that the code is written to match; [ADR 0003](adr/0003-elm-state-machines-screen.md) states the stronger intent.

**Facade modules.** One module sits in front of a folder so callers import a single name:

- [`Domain.Match`](../src/Domain/Match.elm) fronts `Domain/Match/*`. Outside `src/Domain/`, nothing imports `Internal`, `Play`, `Jack`, `Timer` or `Cpu`; they import `Domain.Match` (plus `Domain.Match.Types`, below).
- [`Page.Table.Felt`](../src/Page/Table/Felt.elm) fronts `Page/Table/Felt/*`. Local, Host and Guest import only `Page.Table.Felt`, which re-exports `Config`/`State` as aliases and delegates `fromMatch`/`fromSnapshot` to the sub-modules.
- `Fx` is *not* a facade: `Fx/*` import `Fx` and extend it, and callers import whichever `Fx.*` module they need.

**Why some types live in their own module.** Two Elm rules force this:

1. A module can re-export another module's type under an alias (`type alias Seat = Types.Seat`), but the alias does not bring a custom type's constructors along. So `Domain.Match` re-exports `Card`, `Seat`, `Claim`, `RegState`, `SwapState` and `Match`, but any code that builds or pattern-matches `Action`, `Answer`, `Mode`, `Phase`, `Prompt` or `RegStage` must `import Domain.Match.Types` (its doc comment says so).
2. Elm forbids import cycles. `Domain.Match.Internal` needs `Prompt` (inside `EngineMode`) and `Domain.Match` imports `Internal`; if `Prompt` lived in `Domain.Match` the two would import each other. [`Domain.Match.Types`](../src/Domain/Match/Types.elm) is a type-only leaf both can import. Likewise [`Page.Table.Felt.Chrome`](../src/Page/Table/Felt/Chrome.elm) holds `State`, `Config` and the chrome types because `Felt` imports `Felt/Pile`, `Felt/Seat`, … and those need the same types.

To be honest about it: some types in these modules have very few users. `Drawn` (in `Domain.Match.Types`) is named only inside that module, as the element type of `RegState.drawn`. `MatchChrome` is named only by `Felt.elm` and `Felt/FromMatch.elm`, and `SnapshotChrome` only by `Felt.elm` and `Felt/FromSnapshot.elm`; Local, Host and Guest pass plain record literals and never write the alias name. They exist to name a record shape at the cycle-free spot, not for reuse.

**Same name, different thing.** A few names repeat across modules; the qualifier tells you which one you're looking at:

- `Action`: `Domain.Match.Types.Action` (engine input: `Step`, `Answer`, …) vs `Online.Protocol.Action` (the wire `act`: `Tap`, `Pick`, `Swap`, …).
- `HostIntent`: `Online.HostRules.HostIntent` (what a Guest `act` means) vs `Online.Presence.HostIntent` (what a peer event means for the host).
- `Snapshot`: the type `Online.Protocol.Snapshot` vs the module `Online.Snapshot` that builds one.
- `State`: `StateMachine.State`, `Page.Table.Pacing.State`, `Page.Table.Felt.State`.
- `Outcome`: `Page.Table.Pacing.Outcome` (record) vs `Page.Table.Guest.Outcome` (custom type; `App.GuestLink.Outcome` is an alias of it).

## 3. Domain: the pure rules engine

The card game itself: deck, deal, play/claim, specials (Regolamento, Swap, Jack Rosso, timer), AFK and CPU helpers. No HTML, no ports, no time. **May import** only `Domain.*` and packages (`elm/core`, `the-sett/elm-state-machines`); not `Settings` or `Ports`. Read `Card` and `Types` first; `Match` is the API everything above uses. Rule parity is against [`reference/oracle.html`](../reference/oracle.html) (ADR 0004).

- [`src/Domain/Card.elm`](../src/Domain/Card.elm): the `Card` record and the oracle deck. Look at: `Card`, `buildDeck` (110 cards: two 52-card decks, four `JK`, two `RG`; one J♦ and one `JK` are `special`), `kval`, `isRedJ`, `powerName`, `claimLeftFor`.
- [`src/Domain/Rng.elm`](../src/Domain/Rng.elm): the Match engine's deterministic LCG (linear congruential generator: a one-line seeded pseudo-random formula, so the same seed gives the same numbers). Look at: `randIndex`, `fisherYates`, `listTakeAt`. Its doc comment warns not to merge it with `Domain.Deal.shuffleDeck` (a different LCG on purpose).
- [`src/Domain/Match/Types.elm`](../src/Domain/Match/Types.elm): the custom types callers pattern-match, plus seat/claim records. Look at: `Mode` (`Playing | Prompting Prompt | Jacking | Timing`), `Prompt` (`Regolamento`, `Swap`), `Action`, `Answer`, `Phase`, `RegState`, `Seat`, `Claim`.
- [`src/Domain/Match/Internal.elm`](../src/Domain/Match/Internal.elm): the full `Match` record, the phantom-tagged `EngineMode`, and helpers shared by the phase modules. Look at: `Match`, `EngineMode`, `blankMatch`, `row` (timer band per player count), `checkOut`, `nextAlive`, `take`.
- [`src/Domain/Match/Timer.elm`](../src/Domain/Match/Timer.elm): the timer discard phase. Look at: `startTimer`, `timerStep`.
- [`src/Domain/Match/Cpu.elm`](../src/Domain/Match/Cpu.elm): CPU choices for Regolamento picks and Swap. Look at: `cpuRegPick`, `cpuSwap`.
- [`src/Domain/Match/Jack.elm`](../src/Domain/Match/Jack.elm): the Jack Rosso phase. Look at: `startJack`, `jackStep`.
- [`src/Domain/Match/Play.elm`](../src/Domain/Match/Play.elm): the main play/claim/Regolamento loop (the biggest Domain file). Look at: `step` and `answer` (the only exports), then `handle`, `startClaim`, `regFinish`, `answerSwap`.
- [`src/Domain/Match.elm`](../src/Domain/Match.elm): the facade. Look at: `apply : Action -> Match -> Match` (the single transition), `deal`, `fromLayout` (build a position for tests), getters `mode`, `prompt`, `phase`, `isWaiting`, `winner`, and AFK/CPU helpers `autoStep`, `autoResolve`, `afkMs`, `cpuRegPick`, `cpuSwap` (the AFK timeout itself is the action `apply ExpireAfk`, handled by the private `expireAfk`).
- [`src/Domain/Deal.elm`](../src/Domain/Deal.elm): starts a Match from setup choices and shuffles the deck with its own locked LCG, so a given seed always deals the same deck (see the doc comment). Only Local and Host call `shuffleDeck`; guests never shuffle. Look at: `StartConfig`, `startMatch`, `shuffleDeck`.

Tests: [`tests/Domain/DealTest.elm`](../tests/Domain/DealTest.elm) mirrors `Deal`. The Match tests are split by topic, not one-to-one with `Domain/Match/*`: they all drive the `Domain.Match` facade. [`CoreTest`](../tests/Domain/Match/CoreTest.elm) covers deal, play and claims, elimination; [`SpecialsTest`](../tests/Domain/Match/SpecialsTest.elm) covers JK, first-card invalid, K+Q block, tris burn, Jack Rosso, the Regolamento prompt, and timer expiry and bands; [`AfkTest`](../tests/Domain/Match/AfkTest.elm) covers `cpuRegPick`, `cpuSwap`, `autoStep`/`autoResolve`, `ExpireAfk`. `Card` and `Rng` have no own test file.

## 4. Leaves: Settings and Ports

Two small modules that import nothing from this repo (only packages). **Anyone except Domain may import them**, which is why they sit beside the layer stack rather than in it.

- [`src/Settings.elm`](../src/Settings.elm): the setup form's saved choices and their JSON codec (localStorage key `jusc-setup-v1`, same as the oracle). Look at: `Settings`, `Speed` (`Slow | Norm | Fast`), `PlayerSetup`, `defaults`, `encode`, `decoder`, `clampRoster`.
- [`src/Ports.elm`](../src/Ports.elm): the whole JS port surface, six ports. Look at: `peerCmd`/`peerSub` (PeerJS room), `mediaCmd` (sound/vibrate), `settingsSave`/`settingsLoad`/`settingsLoaded`. The doc comment maps each to its file in `public/ports/`.

Tests: [`tests/SettingsTest.elm`](../tests/SettingsTest.elm). `Ports` has no test (it only declares ports).

## 5. Presentation I: Copy and Fx

Turns Match changes into things a player sees and hears, without drawing HTML. Copy comes **before** Fx (the reverse of how ARCHITECTURE lists them) because `Fx` imports `Copy`. **May import** Domain, leaves, and the rest of its own layer (Fx/Copy/Ui); never Online, Page or App.

- [`src/Copy.elm`](../src/Copy.elm): Italian strings for table chrome and the shared log. Look at: `seatName`, `claimBanner`, `formatTimer`, `afkWaitLog`, `afkPromptLog`, `afkFraction`, `pushLog`.
- [`src/Fx.elm`](../src/Fx.elm): pure presentation events from a before→after pair of Matches; it never calls `Match.apply`. Look at: `Fx` (`Sfx | Buzz | Toast | Shout | Take`), `diff : Match -> Match -> List Fx` (a concat of per-topic functions such as `trisEvents`, `claimEvents`, `winEvents`), `slapCardId`.
- [`src/Fx/Timing.elm`](../src/Fx/Timing.elm): FX durations by speed, reduced-motion rules, seat/pile screen positions, spark specs. Look at: `tkMs`, `scheduleHold` (how long to hold the next move for FX), `reducedMotionSkips`, `seatPct`, `pilePct`.
- [`src/Fx/Overlay.elm`](../src/Fx/Overlay.elm): the toast/shout/take/jackpot overlay state and when to clear it. Look at: `Overlay`, `overlayFrom`, `mergeFxOverlay`, `overlayClearMs`, `hasOverlayVisual`.
- [`src/Fx/Media.elm`](../src/Fx/Media.elm): the sound on/off gate and the JSON sent through `Ports.mediaCmd`. Look at: `gateSound`, `mediaCmds`, `encode`, `decoder`.

Tests: [`tests/CopyTest.elm`](../tests/CopyTest.elm); [`tests/FxTest.elm`](../tests/FxTest.elm) covers `Fx` and all three `Fx/*` modules in one file.

## 6. Presentation II: Ui

Small reusable view helpers. Same layer as Fx/Copy (the review rule treats Fx, Copy and Ui as one layer) but read after them because `Ui.Countdown` imports `Copy` and `Domain.Match`, `Ui.Motion` imports `Fx.Overlay`, and `Ui.FxView` imports `Fx.Overlay` and `Fx.Timing`. Animations come from the `phollyer/elm-motion` package (`Anim.*` imports). **May import** the same as chapter 5.

- [`src/Ui/Focus.elm`](../src/Ui/Focus.elm): two element ids to refocus when overlays close. Look at: `pauseFocusRestore`, `promptFocusRestore`.
- [`src/Ui/Dialog.elm`](../src/Ui/Dialog.elm): accessible dialog attributes for Prompt and pause overlays. Look at: `DialogSpec`, `dialogSpec`, `dialogAttrs`, `dialogTitle`.
- [`src/Ui/Seg.elm`](../src/Ui/Seg.elm): segmented speed/on-off controls for Setup and the pause menu. Look at: `speedSeg`, `segBool`.
- [`src/Ui/Countdown.elm`](../src/Ui/Countdown.elm): the AFK countdown bar on the act button and in modals. Look at: `afkCountdownBar`, `afkModalBar`.
- [`src/Ui/Motion.elm`](../src/Ui/Motion.elm): when toast/shout/modal animations restart, from previous vs next chrome. Look at: `Frame`, `init`, `edgeBump`.
- [`src/Ui/FxView.elm`](../src/Ui/FxView.elm): draws the toast/shout/jackpot/spark overlays. Look at: `FxChrome`, `fxOverlays`.

Tests: [`tests/Ui/DialogTest.elm`](../tests/Ui/DialogTest.elm) (covers `Ui.Focus` too). The other Ui modules have no test file.

## 7. Online: wire protocol and roles

Everything about playing over the network that isn't a screen: the JSON protocol, the connection lifecycle, the host's authority rules and the guest's mirror (ADR 0001). **May import** Online, Presentation, Domain and leaves; never Page or App. Read `Protocol` first: most of the other modules speak its types.

- [`src/Online/Protocol.elm`](../src/Online/Protocol.elm): encode/decode for the wire `st` Snapshot and `act` messages, plus size trimming. Look at: `Snapshot` (short oracle field names like `pl`, `s`, `e`, `tl`), `Action`, `FxEvent`, `PromptView`, `encodeSnapshot`/`decodeSnapshot`, `encodeAction`/`decodeAction`, `trimSnapshot`, `maxWireBytes`.
- [`src/Online/Connection.elm`](../src/Online/Connection.elm): one seat's network lifecycle as a phantom-tagged state machine (Idle → Joining → Lobby → InMatch → Left | HostGone). Look at: `Connection` (opaque), `Event`, `step`, `Role`, `PeerInfo`, `decodePeerEvent`, `encodeJoin`, queries `isLobby`, `code`, `me`, `hostPeer`.
- [`src/Online/GuestMirror.elm`](../src/Online/GuestMirror.elm): the guest's copy of the host's latest Snapshot; drops stale or duplicate `st` by episode and sequence number. Look at: `GuestState`, `applySt` and its `ApplyResult` (`Accepted | Closed | Ignored | Invalid`), `decodeStMsg`, `encodeEmitAct`, `mine`, `mySeat`.
- [`src/Online/FxWire.elm`](../src/Online/FxWire.elm): converts `Fx.Fx` to the wire `Protocol.FxEvent` and back. Look at: `fromLocal` (host side), `fromProtocol` (guest side).
- [`src/Online/Snapshot.elm`](../src/Online/Snapshot.elm): builds the host's `st` view from a Match plus table chrome. Look at: `SnapshotInput`, `makeSnapshot` (returns the Snapshot and its sequence number, which the host keeps for the next one).
- [`src/Online/HostRules.elm`](../src/Online/HostRules.elm): host-side policy kept outside the Match: which peer owns which seat, what a guest `act` means, seat plans for lobby and rematch. Look at: `HostState`, `Binding`, `interpretAct` → `HostIntent`, `seatForPeer`, `decodeActMsg`, `encodeEmitSt`, `encodeClosedSt`, `lobbySeatPlans`, `rematchPlans`.
- [`src/Online/Presence.elm`](../src/Online/Presence.elm): the table-room record (Connection plus code, status, host-gone watch) and peer/leave policy for lobby, host and guest. Look at: `Presence`, `PeerInput`, `handleLobbyPeer`/`handleHostPeer`/`handleGuestPeer` with their `LobbyIntent`/`HostIntent`/`GuestIntent`, `leaveOp`, `leaveCmds`, `randomCode`. It imports `Ports` directly for leave commands.

Tests: [`ProtocolTest`](../tests/Online/ProtocolTest.elm), [`ConnectionTest`](../tests/Online/ConnectionTest.elm), [`GuestMirrorTest`](../tests/Online/GuestMirrorTest.elm), [`SnapshotTest`](../tests/Online/SnapshotTest.elm), [`HostRulesTest`](../tests/Online/HostRulesTest.elm) (also builds Snapshots to test `encodeEmitSt`), [`PresenceTest`](../tests/Online/PresenceTest.elm). `FxWire` has no test file.

## 8. Page: screens

One TEA component per screen, plus the table's shared machinery. **May import** Page, Online, Presentation, Domain and leaves; never App. The order here follows the imports, which differ from "Setup, Lobby, Table, Over": **tables come first** because `Page.Setup` imports `Page.Lobby` and `Page.Table.Local`, `Page.Lobby` imports `Page.Table.Host`, and `Page.Over` imports `Page.Setup` and all three tables. `Page.Lobby` sits between Host and Guest because Guest's `Outcome` has a `BackToLobby Lobby.Model` case.

### 8a. Table machinery

- [`src/Page/Table/Pacing.elm`](../src/Page/Table/Pacing.elm): the shared clock for Local and Host: scheduling the next move, AFK countdowns, the match timer, and running Fx after each Match change. Look at: `State` (Match plus chrome; Local/Host nest it as `pacing`), `Config`, `Outcome`, `Effect` (`Schedule | Media | Focus | SleepClearFx`), `afterMatch` (calls `Fx.diff`), `runSchedule`, `tickClock`, `subscriptions`, `needsHumanTap`.
- [`src/Page/Table/AuthoritativePlay.elm`](../src/Page/Table/AuthoritativePlay.elm): the play loop shared by Local and Host (whoever owns the Match). Look at: `Msg` (`HumanTap | Answer | AutoKick | RunSchedule | Tick | …`), `step : Msg -> Pacing.Config -> Pacing.State -> Outcome`; the private `humanTap` shows the pattern: guard, `Match.apply`, then `Pacing.afterMatch`.
- [`src/Page/Table/Felt/Chrome.elm`](../src/Page/Table/Felt/Chrome.elm): the felt's types, no HTML (the type-leaf from §2). Look at: `State` (everything the felt draws), `Config msg` (the messages the felt can send), `SeatChip`, `CardFace`, `PromptChrome`, `PauseChrome`, `MatchChrome`, `SnapshotChrome`, `takeAt`.
- [`src/Page/Table/Felt/FromMatch.elm`](../src/Page/Table/Felt/FromMatch.elm): projects a Match plus local/host chrome into a felt `State`. Look at: `fromMatch` (the only export).
- [`src/Page/Table/Felt/FromSnapshot.elm`](../src/Page/Table/Felt/FromSnapshot.elm): projects a guest's Snapshot into the same `State`. Look at: `fromSnapshot` (the only export).
- [`src/Page/Table/Felt/Pile.elm`](../src/Page/Table/Felt/Pile.elm): the centre pile, the act button and card faces. Look at: `viewMid`, `viewAct` (wired to `Config.onTap`), `viewCard`.
- [`src/Page/Table/Felt/Seat.elm`](../src/Page/Table/Felt/Seat.elm): seat chips around the table and the take-fly animation. Look at: `viewSeatChip`, `takeFlyNodes`.
- [`src/Page/Table/Felt/Prompt.elm`](../src/Page/Table/Felt/Prompt.elm): the Regolamento pick/play and Jack swap dialogs. Look at: `viewPrompt`.
- [`src/Page/Table/Felt/Pause.elm`](../src/Page/Table/Felt/Pause.elm): pause and menu overlays for host/local and guest. Look at: `viewPause`.
- [`src/Page/Table/Felt.elm`](../src/Page/Table/Felt.elm): the facade the three table pages use. Look at: `Config`, `State`, `fromMatch`, `fromSnapshot`, `view` (assembles seats, pile, act button, FX, prompt, pause).

### 8b. Local and Host tables

- [`src/Page/Table/Local.elm`](../src/Page/Table/Local.elm): single-device play. Look at: `Model` (`pacing` plus `seed`), `Msg`, `begin`, `step` → private `applyPlay` → `AuthoritativePlay.step`, `update`, `effectsToCmd`, `view` (via `Felt.fromMatch`).
- [`src/Page/Table/Host.elm`](../src/Page/Table/Host.elm): online play on the host tab: Local's loop plus `HostState`, guest actions and broadcasting. Look at: `Effect` (`Pace Pacing.Effect | Broadcast`), `begin`, `rematch`, `step`, `applyAct` (a guest `act` becomes a local `Msg`), `applyPresence`, `effectsToCmd`; the private `applyOutcome` and `broadcast` (calls `Online.Snapshot.makeSnapshot`).

### 8c. Lobby, then the Guest table

- [`src/Page/Lobby.elm`](../src/Page/Lobby.elm): create or join an online table before the Match; owns the `Presence`. Look at: `Model`, `Msg`, `Intent` (`Stay | PersistStay | QuitToSetup | BeginHost`), `init`, `update`, `view`; the private `beginHost` starts the host table via `HostTable.begin`.
- [`src/Page/Table/Guest.elm`](../src/Page/Table/Guest.elm): online play on a guest tab: renders the host's Snapshot and sends actions up. Look at: `Model`, `Msg`, `Effect` (`EmitAct` sends an `act`), `applySt` → `apply` → `GuestMirror.applySt`, `Outcome` (`Stay | BackToLobby`), `view` (via `Felt.fromSnapshot`).

### 8d. Setup and Over

- [`src/Page/Setup.elm`](../src/Page/Setup.elm): the start form (players, CPU seats, speed, mode). Look at: `Model`, `Mode` (`Local | Online`), `Msg`, `Intent` (`NoIntent | PersistSettings | StartLocal | EnterLobby`), `update`, `view`.
- [`src/Page/Over.elm`](../src/Page/Over.elm): the result screen for all three table kinds, with rematch, quit and leave. Look at: `Model` (`Local | Host | Guest` results), `fromLocal`/`fromHost`/`fromGuest`, `hydrateGuest`, `Out` (`RematchLocal | RematchHost | LeaveToLobby | QuitToSetup | NoOut`), `update`, `view`.

Tests: [`PacingTest`](../tests/Page/Table/PacingTest.elm), [`LocalTest`](../tests/Page/Table/LocalTest.elm), [`HostTest`](../tests/Page/Table/HostTest.elm), [`GuestTest`](../tests/Page/Table/GuestTest.elm), [`LobbyTest`](../tests/Page/LobbyTest.elm), [`SetupTest`](../tests/Page/SetupTest.elm). `AuthoritativePlay` is covered through `LocalTest`/`HostTest`; `Felt/*` and `Over` have no test file.

## 9. App and Main: wiring

App modules glue the screens to the root model and the ports; they hold little policy of their own. **May import** everything below (App may import App). `Main` may import anything and nothing imports it.

- [`src/App/Env.elm`](../src/App/Env.elm): what all screens share: settings, seed, reduced-motion flag, animation state. Look at: `Env`, `init`, `bumpFrames`.
- [`src/App/Screen.elm`](../src/App/Screen.elm): the outer lifecycle Setup ⇄ Lobby → Table → Over as a phantom-tagged state machine. Look at: `Screen` (opaque), `Event`, `step`, `Query` and `query` (the one way to ask "where are we?"), `TablePlay` (`Local | Host | Guest`), `Root`, `setup`, `withTable`.
- [`src/App/HostLink.elm`](../src/App/HostLink.elm): decodes wire messages for the host table and runs heartbeat/leave. Look at: `handlePeer` (routes `act` to `HostTable.applyAct`), `heartbeat`, `leaveCmds`.
- [`src/App/GuestLink.elm`](../src/App/GuestLink.elm): decodes wire messages for a guest. Look at: `handlePeer` (routes `st` to `GuestTable.applySt`), `checkHostGone`, `Outcome`.
- [`src/App/TableDriver.elm`](../src/App/TableDriver.elm): the only adapter between the root and whichever table is running. Look at: `Msg` (`Local | Host | Guest`), `drive` (calls the right page's `update`), `apply` (writes the table back with `Screen.withTable` and bumps motion via `Env.bumpFrames`), `view`, `setAuto`, `hostConfig`, `guestConfig`.
- [`src/App/Route.elm`](../src/App/Route.elm): root message handling and screen transitions (not URL routing). Look at: `Msgs`, `handleSetup`, `handleLobby`, `handleOver` (interpret page Intents/Outs), `handlePeer` (sends wire messages to Lobby, HostLink or GuestLink by screen), `settingsLoaded`, `gotSeed`, `hostHeartbeat`, `leaveOnline`.
- [`src/Main.elm`](../src/Main.elm): the thin shell. Look at: `Flags` (`reducedMotion`), `Model` (`env` plus `screen`), `Msg`, `init`, `update` (each case forwards to `Route` or `TableDriver`), `subscriptions`, `view`.

Tests: [`tests/App/ScreenTest.elm`](../tests/App/ScreenTest.elm), [`tests/MainTest.elm`](../tests/MainTest.elm). `Env`, `HostLink`, `GuestLink`, `TableDriver` and `Route` have no test file.

## 10. Suggested reading paths

Each hop names the real function; open them side by side.

### Follow one card play (Local)

1. The act button: `Page.Table.Felt.Pile.viewAct` sends `Config.onTap`, which `Page.Table.Local.feltConfig` sets to `HumanTap`.
2. `Main.update` gets `TableMsg` and calls `App.TableDriver.drive`, which calls `Page.Table.Local.update`.
3. `Local.update` → `Local.step` → `HumanTap` → `applyPlay Play.HumanTap` → `Page.Table.AuthoritativePlay.step`.
4. `AuthoritativePlay.humanTap` checks pause/menu/waiting, then calls `Domain.Match.apply Step` (which runs `Domain.Match.Play.step` and `Internal.checkOut`).
5. The new Match goes to `Page.Table.Pacing.afterMatch`, which runs `Fx.diff prev next`, then `Fx.Media.gateSound`, `Fx.Timing.scheduleHold`, `Fx.Overlay.overlayFrom`/`mergeFxOverlay`, and returns an `Outcome` with `Schedule`, `Media`, `Focus` and `SleepClearFx` effects.
6. Back in `Local.update`, `Pacing.armSchedule` stores the delay in `scheduleLeft`, and `effectsToCmd` turns `Media` into `Ports.mediaCmd`. The next (often CPU) move fires on the animation-frame clock: each `Clock` tick runs `Play.Tick` → `Pacing.tickClock`, which counts `scheduleLeft` down and calls `Pacing.runSchedule` at 0. As a backup, `effectsToCmd` also turns `Schedule` into a `Process.sleep` that comes back as `Scheduled`; `Local.step` drops it if its id no longer matches `scheduleId`, which is the case once the clock has already made the move.
7. `App.TableDriver.apply` stores the new table with `Screen.withTable`; `Local.view` → `Felt.fromMatch` → `Page.Table.Felt.FromMatch.fromMatch` → `Felt.view` redraws.

Note that AuthoritativePlay calls `Match.apply` itself and hands the result to Pacing. On the host the same loop runs through `Page.Table.Host.applyPlay`, and `applyOutcome` additionally queues `FxWire.fromLocal outcome.gated` and adds a `Broadcast` effect.

### Follow one online action (guest tap → host → every guest)

Guest tab:

1. `Page.Table.Guest.step` `HumanTap` → `humanTap` checks it's this guest's turn (`GuestMirror.mine`) and returns `EmitAct (Protocol.Tap snap.s)`.
2. `Guest.effectsToCmd` sends `Ports.peerCmd (GuestMirror.encodeEmitAct act)`.
3. `public/ports/peer.js`: `attachPeerPorts` handles `op: "emit"`, and `room.emit` sends it to the host's PeerJS connection.

Host tab:

4. `peer.js` `onHostData` delivers topic `act`; `wireRoom` forwards it as `{ t: "act", peer, data }` on `peerSub`.
5. `Main.subscriptions` (`Ports.peerSub PeerMsg`) → `Main.update` → `App.Route.handlePeer` → on `AtTable (Host …)` → `App.HostLink.handlePeer`.
6. `HostLink.handlePeer` decodes with `Online.HostRules.decodeActMsg` (which uses `Protocol.decodeAction`) and calls `Page.Table.Host.applyAct`.
7. `Host.applyAct` finds the seat with `HostRules.seatForPeer`, maps the action with `HostRules.interpretAct` (`Tap` → `DoTap`), and runs `update HumanTap`: the same `AuthoritativePlay.step` loop as above, ending in `applyOutcome` with a `Broadcast` effect.
8. `Host.effectsToCmd` handles `Broadcast` via `broadcast`: `Online.Snapshot.makeSnapshot` builds the `st`, `HostRules.encodeEmitSt` trims and encodes it (`Protocol.trimSnapshot`, `Protocol.encodeSnapshot`), and `Ports.peerCmd` sends it. Route stores the new host model with `TableDriver.apply`.

Every guest tab:

9. `peer.js` forwards the `st` as `{ t: "st", … }` → `Route.handlePeer` → on `AtTable (Guest …)` (or, for the very first `st`, on `AtLobby`, using an empty guest table that carries the Lobby's Presence; after a match, on `AtOver`) → `App.GuestLink.handlePeer` → `handleSt` decodes with `GuestMirror.decodeStMsg` → `Page.Table.Guest.applySt`.
10. `Guest.applySt` ignores `st` not from the host peer, then `apply` → `Online.GuestMirror.applySt` (episode/sequence dedupe) → `foldAccepted` (`FxWire.fromProtocol`, sound gate, overlay). If the Connection is still in its Lobby state, it is stepped with `MatchStarted`.
11. `Route.applyGuestLink` stores it via `TableDriver.apply`; `Guest.view` → `viewSnap` → `Felt.fromSnapshot` → `Felt.view`.

Note that `Online.HostRules` never calls `Online.Snapshot`: `Page.Table.Host` sits in the middle: it calls `HostRules.interpretAct` on the way in and `Snapshot.makeSnapshot` then `HostRules.encodeEmitSt` on the way out.

### Follow app boot

1. `public/index.html` loads the scripts; `public/ports/settings.js` calls `Elm.Main.init` with `flags: { reducedMotion }`.
2. `Main.init` builds `Env.init flags.reducedMotion` and `Screen.setup Setup.init`, and sends `Ports.settingsLoad ()` plus `Task.perform GotSeed Time.now`.
3. `settings.js` reads localStorage and answers on `settingsLoaded` → `Main` `SettingsLoaded` → `Route.settingsLoaded` (`Settings.decoder`, `Settings.clampRoster`, rebuilds the Setup screen). `GotSeed` → `Route.gotSeed` stores the seed.
4. `Main.view` → `Screen.query` → `AtSetup` → `Page.Setup.view`.
5. In `Page.Setup.update`, `StartMatch` builds a table with `LocalTable.begin` and returns `StartLocal`; `SetMode Online` returns `EnterLobby` with `Lobby.init`. `Route.handleSetup` applies them with `TableDriver.apply` (→ `Screen.withTable`) or `Screen.step (Screen.EnterLobby lobby)`.

## 11. The JS side and the oracle

Elm owns the policy; JS only moves bytes (ADR 0002). The port-to-file table is in [ARCHITECTURE.md §8](ARCHITECTURE.md#8-js--elm-port-contract).

- [`public/index.html`](../public/index.html): sets a `<base>` so local and GitHub Pages paths both work, then loads scripts in this order: PeerJS from a CDN, `ports/media.js`, `ports/peer.js`, `elm.js`, `ports/settings.js`. `settings.js` must come after `elm.js` because it starts Elm.
- [`public/ports/settings.js`](../public/ports/settings.js): boots Elm (`Elm.Main.init` with the `reducedMotion` flag), calls `JuscPeerRoom.attachPeerPorts(app)`, subscribes `mediaCmd` to `JuscAudioPort.handleMediaCmd`, implements `settingsSave`/`settingsLoad` with localStorage key `jusc-setup-v1`, and unlocks audio on the first `pointerdown`.
- [`public/ports/peer.js`](../public/ports/peer.js): `PeerRoom.join` opens a PeerJS room (the host takes the id `jusc-ucs-<code>`); `attachPeerPorts` handles `peerCmd` ops `join`/`leave`/`presence`/`emit`; `wireRoom` forwards `peers`, `st`, `act` and `joined` back on `peerSub`, and `attachPeerPorts` itself sends `error` (join failed) and `left` (after a leave). The host relays guest events to the other guests, except `act`. Exposed as `window.JuscPeerRoom`.
- [`public/ports/media.js`](../public/ports/media.js): Web Audio tone presets (`slap`, `take`, `tris`, `win`, …) and vibration. `handleMediaCmd` accepts `{ op: "sfx" | "buzz" | "unlock" }` and also `{ t: "sfx" | "buzz" }`, which is the shape Elm sends (`Fx.Media.mediaCmds` → `encode`). It plays whatever it's told; the sound setting is applied in Elm (`Fx.Media.gateSound`). Exposed as `window.JuscAudioPort`.
- [`reference/oracle.html`](../reference/oracle.html): the original single-file JS game (PeerJS bundled inline, then the game script). It is **not loaded by the Elm app**. It is the rule-parity reference (ADR 0004): Domain behaviour, AFK windows, deck makeup and the wire field names in `Online.Protocol` follow it, and many doc comments cite it as "oracle".
