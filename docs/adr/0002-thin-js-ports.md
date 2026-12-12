# Thin JS ports

**Status:** accepted

Browser I/O (PeerJS room, audio/vibrate, settings localStorage) lives in thin scripts under `public/ports/`. Elm owns join/leave policy, Snapshot sequencing, and media gating; JS only transports and fans events into ports. Keeping JS thin avoids a second rules engine and makes the Elm Domain the place to change Match behaviour.
