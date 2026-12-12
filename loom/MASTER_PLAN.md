# Loom — Master Plan

> Working name. A headless, accessibility-first UI component library for **Elm** (the Elm equivalent of Base UI / Bits UI / Radix), plus a **centralized design-system compiler** that replaces shadcn's "copy the component files and edit the classes" model with **one config file → many styling adapters**.

---

## 0. TL;DR

Four layers, each usable on its own:

| Layer | What it is | Ships as |
|---|---|---|
| 1. **Headless core** | Behavior, keyboard handling, ARIA, focus management, and state. No visual CSS. | Elm package `loom/elm-headless` |
| 2. **Design config** | Tokens plus component *recipes* (slots, variants, states) in one declarative file ("CSS-in-JSON"). | `design.json` in the user's repo, extending a versioned preset |
| 3. **Compiler + adapters** | Turns the config into code for your styling stack: plain CSS, Tailwind v4, elm-css, elm-ui. | npm CLI `@loom/cli` |
| 4. **Composed components** | shadcn-like ready components = headless parts + generated theme. **Generated code, never hand-edited.** | Generated Elm modules in the user's repo (`Ui.*`) |

How this fixes the shadcn problems:

- **Styling is centralized.** Every visual decision lives in `design.json`, not in class strings spread across copied files.
- **Customize once, globally.** Change the `button` recipe and every button changes. No wrapper components.
- **No merge conflicts on upgrade.** You never edit vendor code. Your config is a *diff* on top of a versioned preset, and upgrades re-run the generator. The CLI tells you when upstream changed a key you override (a key-level three-way check, not a text merge).

---

## 1. Assumptions and scope

- **"Elm UI" means a UI library written in Elm**, not a fork of `mdgriffith/elm-ui`. `elm-ui` is supported as one *rendering/styling adapter*.
- Target: Elm 0.19.1, evergreen browsers. We lean on modern platform features (Popover API, `<dialog>`, invoker commands, CSS anchor positioning, `inert`, `:has()`) and keep an opt-in fallback for gaps.
- Accessibility follows the WAI-ARIA Authoring Practices Guide (APG) patterns and WCAG 2.2 AA as the floor.
- The design config format is **framework-agnostic** by design. Elm is the first consumer, but the same `design.json` could later theme Bits UI, Base UI, or plain HTML. This is a strategic option, not v1 scope.

**Non-goals for v1:** data grid, rich-text editor, charts, drag-and-drop, and a visual theme builder (the docs get a live JSON playground instead).

---

## 2. Design principles

1. **The platform first.** If the browser does it accessibly (top layer, light dismiss, inertness, focus return), use it instead of reimplementing it. In Elm this matters even more because Elm can't call DOM methods directly.
2. **Behavior and style never mix.** The headless core emits a stable **data-attribute contract** (`data-state`, `data-disabled`, `data-highlighted`, `data-orientation`, `data-side`, `data-part`, `data-scope`). Styling targets only this contract.
3. **One source of truth per concern.** Behavior: the Elm package. Visuals: `design.json`. Component/part/state names: `contract.json`, which generates both the Elm attribute helpers and the JSON Schema for recipes.
4. **Users own deltas, not copies.** Users only write overrides on top of a preset. Generated files carry a "do not edit" header and are always safe to regenerate.
5. **Accessibility is enforced, not documented.** It is checked by types, `elm-review` rules, compiler lints (contrast, focus-visible, target size), and automated screen-reader tests.
6. **Type safety flows from config to code.** Variants declared in JSON become Elm custom types. Removing a variant from the config causes compile errors at every call site.

---

## 3. Architecture

```mermaid
flowchart LR
  subgraph lib [Loom library]
    contract[contract.json<br/>components, parts, states]
    core[Elm package<br/>loom/elm-headless]
    preset[@loom/preset-default<br/>design.json]
    cli[@loom/cli<br/>compiler]
    elements[@loom/elements<br/>optional custom elements]
  end

  subgraph app [User app]
    userCfg[design.json<br/>extends preset + overrides]
    gen[Generated<br/>Ui.Theme.* + Ui.* + loom.css]
    appCode[App code]
  end

  contract --> core
  contract --> cli
  preset --> userCfg
  userCfg --> cli
  cli --> gen
  core --> appCode
  gen --> appCode
  elements -.-> appCode
```

Compiler pipeline:

```
load → resolve "extends" → deep-merge overrides → validate (JSON Schema + token refs + contract)
     → a11y lints → normalized IR → adapters emit (CSS / Tailwind / elm-css / elm-ui / Elm types)
```

---

## 4. Layer 1 — Headless Elm core

### 4.1 API shape: attributes first, parts on top

Elm has three incompatible HTML types (`Html`, elm-css `Html.Styled`, elm-ui `Element`). They all accept plain `Html.Attribute msg` (through `fromUnstyled` and `htmlAttribute`). So the core API is **attribute-level**, in the spirit of react-aria hooks or Melt UI builders:

```elm
import Loom.Tabs as Tabs
import Ui.Theme.Tabs as T -- generated from design.json

view : Model -> Html Msg
view model =
    Tabs.view
        { id = "settings"
        , items = [ Account, Password ]
        , toKey = tabKey
        , selected = model.tab
        , onSelect = SelectTab
        , state = model.tabsState
        , toMsg = TabsMsg
        , orientation = Tabs.Horizontal
        , activation = Tabs.Automatic
        }
        (\tabs ->
            Html.div (T.root {})
                [ Html.div (tabs.list ++ T.list {})
                    [ Html.button (tabs.trigger Account ++ T.trigger { size = T.Md }) [ Html.text "Account" ]
                    , Html.button (tabs.trigger Password ++ T.trigger { size = T.Md }) [ Html.text "Password" ]
                    ]
                , Html.div (tabs.panel Account ++ T.panel {}) [ accountForm ]
                , Html.div (tabs.panel Password ++ T.panel {}) [ passwordForm ]
                ]
        )
```

`tabs.trigger Account` returns every behavior attribute: `role="tab"`, `id`, `aria-selected`, `aria-controls`, roving `tabindex`, the keydown decoder, and `data-state` / `data-orientation`. The user picks the element. This is the "render prop / asChild" equivalent, and it is idiomatic in Elm.

On top of this sits a **parts API** (Base UI style). It renders sensible default elements, accepts an `attrs` escape hatch, and exists per renderer: `Loom.Html.Tabs`, `Loom.Styled.Tabs`, and `Loom.Element.Tabs`. Parts are thin wrappers over the attribute API and could be generated.

### 4.2 State model (to be fixed by ADR-001 after a spike)

- **Domain values belong to the user's model**: selected tab, checked state, slider value, select value. Changes are reported through `onX : value -> msg` callbacks in the view config. Elm is always "controlled".
- **Ephemeral UI state belongs to an opaque `State`**: highlighted index, typeahead buffer, pointer modality. It is updated through `update : Msg -> State -> ( State, Cmd Msg )`. The `Cmd` exists mainly for focus (`Browser.Dom.focus`) and measurement.
- **Platform-owned state stays in the DOM** where possible. Popover and dialog open state is driven by `popover`, `commandfor`/`command`, and `<details name>`, and synced back to Elm through `toggle`/`close` events only if the app cares about it.
- All components use the same signature, so learning one teaches all of them.

### 4.3 IDs

Elm has no `useId`. The root config requires an `id`, and part IDs are derived deterministically (`settings-trigger-account`, `settings-panel-account`) through `toKey`. An `elm-review` rule flags duplicate literal IDs.

### 4.4 Platform features per component

| Need | Native mechanism | Fallback |
|---|---|---|
| Overlays above everything, no portals | Popover API (`popover="auto"/"manual"/"hint"`) top layer | — (Baseline) |
| Open/close without JS | Invoker commands (`commandfor`, `command="toggle-popover"/"show-modal"/"close"`) | `<loom-invoker>` custom element |
| Modal focus containment and inertness | `<dialog>` + `showModal()` | — |
| Light dismiss for dialogs | `closedby="any"` | Elm backdrop click handler |
| Body scroll lock | Pure CSS: `html:has(dialog:modal) { overflow: hidden }` | — |
| Anchored positioning and flipping | CSS anchor positioning (`anchor-name`, `position-anchor`, `position-try`) | `<loom-anchor>` element wrapping Floating UI |
| Exclusive accordion | `<details name="…">` | Elm-managed state |
| Hover/focus tooltips | `interestfor` (progressive) | Elm timers plus `popover="hint"` |

Browser support for the newer rows (anchor positioning, `closedby`, `interestfor`, `popover="hint"`) is **verified in the Phase 0 spike**, and that spike decides whether each feature is the default or a progressive enhancement.

### 4.5 `@loom/elements` (optional, roughly 3 KB)

A few framework-free custom elements for things pure Elm can't do: controlled `showPopover()`/`showModal()` driven by an attribute, an anchor-positioning fallback, and focus restore in edge cases. They are **opt-in**. The pure-Elm path must cover roughly 90% of use cases. Elm packages can't ship JS, which is why this is a separate npm package.

### 4.6 Behavioral CSS vs visual CSS

Base UI ships zero CSS. We ship one tiny **behavioral** layer that is not a theme: `[hidden]` handling, popover reset, scroll lock, and `forced-colors` focus fallbacks. It sits in `@layer loom.behavior`, is separate from the theme, and is documented line by line.

---

## 5. Layer 2 — Design config ("CSS-in-JSON")

### 5.1 Format

- **Canonical format: JSON** with `$schema`, which gives autocompletion and validation in every editor with zero setup. YAML and JSONC are accepted as conveniences, and a typed `loom.config.ts` is an option for JS-heavy teams.
- **Tokens follow the W3C Design Tokens (DTCG) format** (`$value`, `$type`), so Figma Tokens Studio and Style Dictionary interoperate.
- **Recipes** use a slot-recipe model (similar to Panda CSS or tailwind-variants), keyed by the contract's parts and states.

```json
{
  "$schema": "https://loom.dev/schema/v1.json",
  "extends": ["@loom/preset-default"],

  "tokens": {
    "color": {
      "accent":    { "$type": "color", "$value": "oklch(0.62 0.19 260)" },
      "accent-fg": { "$type": "color", "$value": "oklch(0.98 0 0)" }
    },
    "radius": { "md": { "$type": "dimension", "$value": "0.5rem" } }
  },

  "themes": {
    "dark": { "selector": ".dark", "tokens": { "color": { "accent": { "$value": "oklch(0.72 0.17 260)" } } } }
  },

  "components": {
    "button": {
      "base": {
        "root": {
          "display": "inline-flex", "gap": "{space.2}", "borderRadius": "{radius.md}",
          "minHeight": "{size.target-min}",
          "_focusVisible": { "outline": "2px solid {color.ring}", "outlineOffset": "2px" },
          "_disabled": { "opacity": 0.5, "cursor": "not-allowed" }
        }
      },
      "variants": {
        "intent": {
          "primary": { "root": { "background": "{color.accent}", "color": "{color.accent-fg}" } },
          "ghost":   { "root": { "background": "transparent", "_hover": { "background": "{color.muted}" } } }
        },
        "size": { "sm": { "root": { "paddingInline": "{space.2}" } }, "md": { "root": { "paddingInline": "{space.4}" } } }
      },
      "compoundVariants": [
        { "when": { "intent": "ghost", "size": "sm" }, "root": { "paddingInline": "{space.1}" } }
      ],
      "defaults": { "intent": "primary", "size": "md" }
    }
  }
}
```

- **Conditions** (`_hover`, `_focusVisible`, `_open`, `_highlighted`, `_disabled`, `_rtl`, `_reducedMotion`, `_forcedColors`) come from the contract and map to `[data-state=open]`, `:focus-visible:not([data-disabled])`, and so on. Custom conditions can be declared.
- **Slots per component** are validated against `contract.json`. Typos such as `"triger"` are schema errors with autocomplete suggestions.

### 5.2 Overrides and the upgrade story (the core shadcn fix)

The user's `design.json` contains **only deltas**:

```json
{
  "extends": ["@loom/preset-default@^1"],
  "components": { "button": { "base": { "root": { "borderRadius": "{radius.full}" } } } }
}
```

Merge semantics:

- Deep merge by default.
- `"$replace": true` replaces a subtree instead of merging it.
- `null` deletes a key or variant.
- Multiple `extends` entries apply left to right (for example a brand preset plus a density preset).

`loom.lock.json` records the preset version and, **for every key the user overrides, a hash of the upstream value at the time of override**. On `loom upgrade`:

1. Regenerate everything. User overrides keep winning automatically.
2. Report keys where upstream *changed something you override* ("preset changed `button.base.root.borderRadius` 0.375rem → 0.5rem; you override it with `{radius.full}`; keep yours?").
3. Report new variants and slots added upstream.

No text merges and no conflict markers. Upgrades become a review of a short report.

---

## 6. Layer 3 — Compiler and adapters

### 6.1 Adapters

Each adapter implements one interface over the normalized IR: `emitTokens`, `emitRecipes`, `emitElmTheme`.

| Adapter | Emits | Elm theme functions return | Notes |
|---|---|---|---|
| **css** (default) | `loom.css` with `@layer loom.behavior, loom.tokens, loom.recipes, app;`, CSS custom properties, readable classes (`.ui-button`, `.ui-button--intent-primary`) | `List (Html.Attribute msg)` (classes) | Zero runtime. Cascade layers mean app CSS always wins without specificity fights. |
| **tailwind** (v4) | `loom.tailwind.css` with `@theme` tokens, `@custom-variant data-open (&[data-state=open])`, and `@source inline(...)` listing every generated class so the scanner finds them | `List (Html.Attribute msg)` (utility class strings) | For teams already on Tailwind. |
| **elm-css** | No CSS file; tokens as Elm values | `List Css.Style` / `Html.Styled.Attribute msg` | Fully type-checked. |
| **elm-ui** | Tokens as Elm values | `List (Element.Attribute msg)` | elm-ui can't target arbitrary selectors such as `[data-state]`. State styles fall back to a small generated CSS file plus class attributes. Documented as a limitation. |

The **Elm types are the same across adapters**. `T.trigger { size = T.Md }` has the same signature whichever adapter you pick, so switching adapters is a config change plus a regenerate, not a rewrite.

### 6.2 Generated Elm example

```elm
-- GENERATED by @loom/cli from design.json — do not edit. Run `loom gen`.
module Ui.Theme.Button exposing (Intent(..), Size(..), root, icon)

type Intent = Primary | Ghost
type Size = Sm | Md

root : { intent : Intent, size : Size } -> List (Html.Attribute msg)
```

`defaults` in the config generate a `rootDefault : List (Html.Attribute msg)` convenience, and builder-style helpers (`Button.root |> Button.intent Ghost`) are an option to decide in ADR-004.

### 6.3 Compile-time accessibility lints (errors by default, each can be downgraded)

- **Contrast**: every `color`/`background` pair a recipe can produce, across variants × themes × states, must meet WCAG AA (4.5:1 text, 3:1 large text and UI). APCA can be reported as information.
- **Focus visibility**: every interactive component's root must define `_focusVisible` with a visible indicator of at least 3:1 contrast.
- **Target size**: interactive roots must resolve to at least 24×24 CSS px (WCAG 2.5.8).
- **Motion**: transitions and animations are automatically wrapped in `@media (prefers-reduced-motion: no-preference)` unless opted out.
- **Forced colors**: each recipe gets an automatic `@media (forced-colors: active)` fallback using system colors.
- **RTL**: logical properties are enforced. `marginLeft` is a warning that suggests `marginInlineStart`.

### 6.4 CLI commands

`loom init` (pick adapter and preset), `loom gen` (+ `--watch`), `loom check` (validation and lints, CI-friendly), `loom upgrade`, `loom eject <component>`, `loom tokens export --format=figma|style-dictionary`.

Generation of Elm code goes through `elm-codegen` (or typed string templates if that turns out simpler), followed by `elm-format`.

---

## 7. Layer 4 — Composed components (the shadcn equivalent, without copies)

`loom gen` also emits `Ui.Button`, `Ui.Dialog`, `Ui.Tabs`, and so on. These wire headless parts to the generated theme with a simple API:

```elm
Ui.Tabs.view
    { id = "settings", items = tabs, selected = model.tab, onSelect = SelectTab
    , state = model.tabsState, toMsg = TabsMsg, label = tabLabel, panel = tabPanel }
```

- **Styling changes** happen in `design.json`. You never touch these files.
- **Structural changes** (a different layout or extra parts) mean writing your own composition from the headless API, still using `Ui.Theme.*` for styles, so styling stays centralized.
- **Last resort**: `loom eject tabs` copies the module into your source tree, removes it from generation, and records that in the lockfile. `loom upgrade` then warns you when the generated template changed so you can review it by hand. This is explicit, tracked, and rare.

---

## 8. Accessibility program

1. **Spec per component before code**: APG pattern, roles and states, a **keyboard table as data** (`keyboard.json`), focus behavior, screen-reader announcement expectations, RTL behavior, and touch/pointer behavior. The keyboard table generates both docs and tests.
2. **Type-level enforcement**: an accessible name is mandatory. Icon-only buttons need a `label : String`, and dialogs need a `title` or `labelledBy`. No hard-coded English strings anywhere (i18n labels for "Close", "Previous month", and the like are required config).
3. **`elm-review` rules package (`loom/elm-review-loom`)**: parts used outside their root, missing labels, duplicate IDs, `onClick` on a non-interactive element when a Loom part exists, and positive `tabindex`.
4. **Automated testing**:
   - `elm-test` + `Test.Html.Query` for ARIA attribute assertions.
   - `elm-program-test` for keyboard and interaction flows driven by `keyboard.json`.
   - Playwright on Chromium, Firefox, and WebKit with `axe-core` on every example.
   - Guidepup for automated VoiceOver and NVDA runs on core flows.
5. **Manual release gate**: a screen-reader matrix covering VoiceOver + Safari (macOS and iOS), NVDA + Firefox/Chrome, JAWS + Chrome, and TalkBack + Chrome. Also covered: keyboard only, 200%/400% zoom, forced colors, reduced motion, and RTL.
6. **Public a11y status page** per component, listing what was tested, with which assistive technology, and any known issues.

---

## 9. Roadmap

Each phase ends with a demo, docs pages, a passing a11y gate, and a tagged release.

### Phase 0 — Foundations and spikes (2–3 weeks)
- Monorepo, CI, contract.json v0, ADRs 001–006.
- **Spike A (state model):** build Tabs three ways and pick one (ADR-001).
- **Spike B (platform):** Popover, Dialog, and invoker commands from pure Elm. Write the browser support matrix and decide the fallbacks.
- **Spike C (compiler):** `design.json` → css adapter + Elm theme module for Button only. Validates the end-to-end loop.
- Exit: one themed, accessible Tabs and Button working through the full pipeline.

### Phase 1 — Primitives and the compiler MVP (4–6 weeks)
- Components: Button, Toggle, Label, Field + Fieldset (descriptions and errors wired with `aria-describedby`), Checkbox, Switch, Radio Group, Separator, VisuallyHidden, Progress, Meter, Collapsible, Accordion.
- Compiler: extends/merge, lockfile, all lints, css + elm-css adapters, `init` / `gen` / `check`.
- `@loom/preset-default` v0.
- Exit: alpha release of the Elm package and CLI.

### Phase 2 — Composite widgets (4 weeks)
- Tabs, Toggle Group, Toolbar, Slider (range, RTL, vertical), Number Field.
- Shared utilities: roving focus, typeahead, collection navigation (home/end/page, wrap, skipping disabled items).
- Tailwind adapter, `upgrade` with the override-drift report.

### Phase 3 — Overlays (5–6 weeks)
- Dialog, Alert Dialog, Popover, Tooltip, Preview Card, Menu (with submenus), Context Menu, Menubar, Toast (live-region announcer rendered once at the app root).
- `@loom/elements` (anchor fallback, controlled open).
- elm-ui adapter.
- Exit: beta release.

### Phase 4 — Complex inputs (6–8 weeks)
- Listbox, Select, Combobox / Autocomplete (APG combobox pattern with `aria-activedescendant`), Navigation Menu, Calendar + Date Picker (locale-aware via required config), Tree View.
- Exit: 1.0 after a full manual SR matrix pass and an external a11y audit if budget allows.

### Phase 5 — Ecosystem (ongoing)
- More presets (minimal, dense, brutalist), Figma token sync, `design.json` adapters for non-Elm targets (Svelte/Bits UI, React/Base UI, plain HTML) to fulfil the framework-agnostic promise.

---

## 10. Repository layout

```
loom/
  contract/              contract.json (+ JSON Schema), single source for parts and states
  packages/
    elm-headless/        Elm package (elm.json, src/Loom/*.elm, tests/)
    elm-review-loom/     elm-review rules
    cli/                 TypeScript: loader, merge, schema, lints, IR, adapters/
    preset-default/      design.json
    elements/            optional custom elements
  examples/              one app per adapter (html+css, tailwind, elm-css, elm-ui)
  docs/                  docs site with live examples and a JSON theme playground
  e2e/                   Playwright + axe + Guidepup
  adr/                   architecture decision records
```

Tooling: pnpm workspaces, TypeScript (Node ≥ 20) for the CLI, Vitest with golden-file snapshots per adapter, elm-test / elm-program-test / elm-review / elm-format, Changesets for npm, and `elm bump` for Elm (Elm enforces semver automatically).

---

## 11. Docs

Per component page: a live demo per adapter, the anatomy (parts ↔ data attributes), the keyboard table (generated), ARIA notes, the a11y test status, the recipe from the default preset, and copyable override snippets.

A **theme playground** lets you edit `design.json` in the browser, compiles it in-browser (the CLI core must be isomorphic, with no Node-only APIs in the compiler core), shows the live result plus lint errors, and exports the JSON.

Stack decided in ADR-006: elm-pages (dogfooding) or Astro with Elm islands.

---

## 12. Risks and mitigations

| Risk | Mitigation |
|---|---|
| Elm can't call DOM methods (`showModal`, `showPopover`, measurement) | Platform-first declarative APIs plus a tiny opt-in `@loom/elements`. Spike B confirms it early. |
| Newer browser features not universally shipped | Support matrix in Phase 0. Every progressive feature has a tested fallback. |
| Config schema grows into a second CSS language | Keep a hard rule: values are CSS. Only conditions, token refs, and variant structure are Loom-specific. Anything else goes through `"css"` raw blocks. |
| elm-ui can't express state selectors | Hybrid output (attributes + generated CSS file), documented clearly. |
| Small Elm ecosystem and adoption | The framework-agnostic design config is useful outside Elm (Phase 5). The headless package stands alone without the compiler. |
| Tailwind scanner misses generated classes | `@source inline(...)` safelist emitted by the adapter, covered by a test. |
| Override-drift reports get noisy | Report only keys the user actually overrides, grouped by component, with `--accept-upstream` / `--keep-mine` flags. |

---

## 13. ADRs to write in Phase 0

1. **ADR-001** Component state and message pattern (from Spike A).
2. **ADR-002** Data-attribute contract and naming (`data-state` values, `data-part` / `data-scope`).
3. **ADR-003** Config format: JSON canonical with DTCG tokens; merge semantics; lockfile format.
4. **ADR-004** Generated Elm theme API: record arguments vs builder pipeline.
5. **ADR-005** Browser support policy and fallbacks (from Spike B).
6. **ADR-006** Docs stack.

---

## 14. Concrete first steps

1. Create the `loom` repo with the layout above, CI running elm-test, elm-review, Vitest, and Playwright.
2. Write `contract.json` v0 for Button and Tabs, plus the JSON Schema generator that consumes it.
3. Spike A: Tabs with three state patterns, assessed on API ergonomics, boilerplate, and testability. Write ADR-001.
4. Spike B: an Elm page with `popover`, `<dialog>` + `commandfor`, and anchor positioning, tested in Chromium, Firefox, and WebKit with VoiceOver and NVDA. Write ADR-005.
5. Spike C: minimal compiler doing load → merge → validate → css adapter + `Ui.Theme.Button` generation, with a golden test.
6. Wire it end to end in `examples/html-css`, then demo and review before Phase 1.
