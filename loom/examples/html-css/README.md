# Loom html-css example

Elm demo that wires `@loom/elm-headless` (Tabs, Button, Popover, Dialog) with
generated `Ui.Theme.*` modules and `loom.css` from `@loom/preset-default`.

Generated files (`loom.css`, `Ui/Theme/*.elm`, `public/main.js`, `public/loom.css`)
are produced on build and are gitignored.

## Dev (Elm DX)

**elm-watch** owns Elm compile, hot reload, static serving, and CSS hot reload.
A small chokidar script re-runs `loom gen` when design files change.

From `loom/`:

```bash
pnpm install
pnpm dev:example
```

Open [http://127.0.0.1:4173](http://127.0.0.1:4173).

| Change | Result |
|---|---|
| `Main.elm` or `packages/elm-headless` | Elm hot reload |
| `design.json` or `packages/preset-default/design.json` | `loom gen` → CSS / theme Elm reload |

`ELM_WATCH_HOST=127.0.0.1` keeps the server off the LAN.

## Production-ish build

```bash
pnpm build:example
```

Then serve `public/` with any static file server.
