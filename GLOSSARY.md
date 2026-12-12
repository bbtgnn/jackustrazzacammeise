# Jack U'Strazze Cammeise

Domain language for the card Match played at a Table of Seats.

## Language

**Match**:
One in-progress game: deck, center pile, claims, phases, timer, prompts, and elimination.
_Avoid_: Game (as the primary term), session, round (except as a timer band)

**Table**:
The online room identified by a short code, with a host and connected guests.
_Avoid_: Room, lobby (lobby is a UI screen, not the durable concept), peer group

**Seat**:
A player slot in a Match (human or CPU), with a name and a personal deck.
_Avoid_: Player (when you mean the slot), peer (network identity), participant

**Host**:
The Seat (and browser tab) that owns Match authority and must stay open for online play.
_Avoid_: Server, banco (UI copy only)

**Guest**:
A connected client at a Table that mirrors Match state and sends actions to the Host.
_Avoid_: Client (when you mean the role), spectator (unless watch-only is explicitly in scope)

**Snapshot**:
The Host-authored view of Match state broadcast to Guests (`st`).
_Avoid_: Sync document, CRDT, full engine dump

**Action**:
An intent submitted into the Match engine (locally or from a Guest as `act`).
_Avoid_: Event (unless you mean UI), message (wire envelope only)

**Claim**:
A forced discard series on the center pile (Asso / 2 / 3 / K and blockers).
_Avoid_: Challenge, attack, bet

**Prompt**:
A blocking interactive stage inside a Match (Regolamento pick/play, Jack swap) that must resolve before normal play continues.
_Avoid_: Modal (UI chrome), dialog (implementation)

**Connection**:
The network lifecycle of a Seat at a Table (disconnected → joining → in lobby / in Match → left).
_Avoid_: Session (overloaded), socket, PeerJS (implementation)

**Presence**:
The online table-room record and peer/leave policy for a connected Seat (`Online.Presence`).
_Avoid_: Session (do not use — see guidance below)

**Fx**:
Pure presentation events derived from Match before→after diffs (`Fx`, `Fx/*`).
_Avoid_: Effect (Elm Cmd), animation (when you mean the event), SFX alone

**Felt**:
The projected table chrome and shared view for Local / Host / Guest (`Page.Table.Felt`).
_Avoid_: Board, canvas, table UI (when you mean this projection)

**Pacing**:
The shared schedule / AFK / timer clock used by Local and Host table play (`Page.Table.Pacing`).
_Avoid_: Clock alone, tick loop, scheduler (implementation)

**Oracle**:
The bundled JS rule monolith at `reference/oracle.html`, used as the parity source of truth.
_Avoid_: Spec, golden file (tests may cite it), live runtime for the Elm app

**Regolamento**:
The Prompt stage for pick/play of ranked cards (`Prompt` = Regolamento …).
_Avoid_: Rulebook screen, specials (broader Match quirks)

**banco**:
UI/copy name for the Host seat; prefer **Host** in code and docs.
_Avoid_: Using banco as the primary engineering term

**tris**:
A cleared-center scoring event / counter on the Match (`Match.tris`); not a “round”.
_Avoid_: Round, trick (when you mean this clear)

**Route**:
`App.Route` — screen transition handlers between Setup / Lobby / Table / Over (not URL routing).
_Avoid_: Router, URL, navigation (browser history)

**TableDriver**:
`App.TableDriver` — the sole Root↔Table drive/view adapter for Local / Host / Guest table TEA.
_Avoid_: Sync (old name), page controller

**HostLink**:
`App.HostLink` — host-side online wiring kept out of page modules.
_Avoid_: HostOut (old name), HostRules (role helpers, not Root I/O)

**GuestLink**:
`App.GuestLink` — guest-side online wiring / `Outcome` kept out of page modules.
_Avoid_: GuestOut (old name), GuestMirror (Snapshot apply helpers, not Root I/O)

### Session guidance

**Do not use Session.** Network room state → **Presence** (`Online.Presence`; was `Online.Session` / nested session fields). Match start/shuffle helpers → **Deal** (`Domain.Deal.startMatch` / `shuffleDeck`; was Local.Session deal helpers). Connection still lists Session under `_Avoid_`.
