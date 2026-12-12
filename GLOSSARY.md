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
