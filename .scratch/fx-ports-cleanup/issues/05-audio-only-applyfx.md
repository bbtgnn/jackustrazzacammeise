# 05: Audio-only media bridge + delete dead JS FX

**What to build:** Final shrink: `applyFx` / media bridge handles only unlock/sfx/buzz. Delete dead JS (`letters`, toast/shout DOM helpers, take/jackpot/sparks). Confirm `public/index.html` + JS files stay small. Optional: extract leftover CSS keyframes once motion owns them.

**Blocked by:** 04 — Jackpot + sparks in Elm (elm-motion)

**Status:** done

- [x] No take/shout/jackpot/sparks/letters orchestration left in `public/js`
- [x] Inline script in `index.html` (if any) is bootstrap + port subscribe only
- [x] `npm test` + `npm run build` pass
- [x] Rough LOC: audio-port + peer-room only substantial JS; shell HTML tiny
