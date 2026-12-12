# Host-authoritative Snapshots

**Status:** accepted

Online Guests do not run the Match engine for authority. The Host applies Actions, projects Match + chrome into a Snapshot (`st`), and broadcasts that view; Guests mirror `st` and send `act` intents back. We chose a single authority over CRDT/full-engine sync so disconnects and rematches stay simple and the Host tab remains the source of Match truth.
