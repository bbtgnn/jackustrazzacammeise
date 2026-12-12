# Jack U'Strazze Cammeise (Elm rebuild)

**Live site (JS monolith on `main`):** https://bbtgnn.github.io/jackustrazzacammeise/

This branch (`coord/elm-rebuild`) is **local Elm development only**. It does not deploy to GitHub Pages.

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
- Italian player notes for the live JS site: see [LEGGIMI.txt](LEGGIMI.txt).
- Rule oracle: `oracle/index.html`.
