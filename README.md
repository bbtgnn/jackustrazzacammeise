# Jack U'Strazze Cammeise (Elm rebuild)

**Live site (JS monolith on `main`):** https://bbtgnn.github.io/jackustrazzacammeise/

This branch (`coord/elm-rebuild`) is **local Elm development only**. It does not deploy to GitHub Pages.

## Reading guide

1. [docs/ARCHITECTURE.md](docs/ARCHITECTURE.md) — layers, Match→Snapshot flow, port contract
2. [docs/READING-GUIDE.md](docs/READING-GUIDE.md) — bottom-up tour of every module for Elm newcomers
3. [GLOSSARY.md](GLOSSARY.md) — domain language (Presence, Fx, Felt, …)
4. [docs/adr/](docs/adr/) — architectural decisions
5. [docs/LEGGIMI.md](docs/LEGGIMI.md) — Italian notes for the live JS site
6. [reference/oracle.html](reference/oracle.html) — rule oracle (parity source)

## Local Elm

```bash
npm ci
npm run dev    # prints App URL (http://127.0.0.1:4173/) + elm-watch hot
npm test       # optional
```

One-shot production build (no watch):

```bash
npm run build
# serve the `dist/` folder
```

After editing `public/`, run `npm run sync:public` or restart `npm run dev`.

## Notes

- Host rule (online JS site): keep the host tab open.
- Italian player notes for the live JS site: see [docs/LEGGIMI.md](docs/LEGGIMI.md).
- Rule oracle: `reference/oracle.html`.
- JS ports live under `public/ports/` (`peer.js`, `media.js`, `settings.js`).
