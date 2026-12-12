# 03 — Online table deep module

## Done means

- Extract Host/Guest Table update + online-specific view helpers into deep modules that take typed Host/Guest Table state from the App FSM.
- Wire (`st`/`act`) still via `Online.Protocol` + ports; Host remains authoritative.
- `npm test` · `npm run build` green.

## Acceptance

- [x] Host and Guest Table paths no longer sprawl as the bulk of `Main` update
- [x] Snapshot/Match roles stay clear (Guest = Snapshot, Host = Match)
- [x] Online tests still pass / extended where needed
- [x] Checks green

## Blocked by

01-app-fsm
