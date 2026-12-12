# 05 — Thin PeerRoom (JS)

## Done means

- Shrink `public/js/peer-room.js` toward transport-only: join/leave/presence/emit + event fan-in; push remaining policy that belongs in Elm into `Online.*` / App FSM.
- Named presets / audio stay in `audio-port.js`; do not re-fatten the shell.
- `npm test` · `npm run build` green; online Host/Guest still connect (manual UAT if feasible).

## Acceptance

- [x] PeerRoom JS is thinner; documented what moved to Elm
- [x] Port contract (`peerCmd` / `peerSub`) stable or intentionally versioned with Elm adapters
- [x] Online connection tests green
- [x] Checks green

## Blocked by

04-main-thin-views (prefer after Main thin so port call sites are localized)
