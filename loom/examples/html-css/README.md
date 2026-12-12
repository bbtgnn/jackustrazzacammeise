# Loom html-css example

Elm demo that wires `@loom/elm-headless` (Tabs, Button, Popover, Dialog) with
generated `Ui.Theme.*` modules and `loom.css` from `@loom/preset-default`.

Generated files (`loom.css`, `Ui/Theme/*.elm`, `main.js`) are produced on build
and are gitignored.

## From `loom/`

```bash
pnpm install
pnpm --filter example-html-css build
pnpm --filter example-html-css dev
```

Root shortcuts:

```bash
pnpm build:example
pnpm dev:example
```

`dev` serves the package root at [http://localhost:4173](http://localhost:4173).
