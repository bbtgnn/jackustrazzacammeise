import { partClassName, variantClassName } from "./class-names.js";
import { isPlainObject, type JsonObject, type JsonValue } from "./merge.js";
import type { LoomCondition, LoomContract } from "./schema.js";

/** camelCase / mixed → kebab-case CSS property names. */
export function toKebab(prop: string): string {
  return prop
    .replace(/([a-z0-9])([A-Z])/g, "$1-$2")
    .replace(/_/g, "-")
    .toLowerCase();
}

function isMotionProp(prop: string): boolean {
  const kebab = toKebab(prop);
  return (
    kebab === "transition" ||
    kebab === "animation" ||
    kebab.startsWith("transition-") ||
    kebab.startsWith("animation-")
  );
}

function indent(lines: string[], spaces: number): string[] {
  const pad = " ".repeat(spaces);
  return lines.map((line) => (line.length === 0 ? line : pad + line));
}

/** Walk DTCG token tree; emit `--path-with-dashes: value` for `$value` leaves. */
function collectTokenVars(
  node: JsonValue,
  path: string[],
  out: string[],
): void {
  if (!isPlainObject(node)) return;
  if ("$value" in node) {
    const value = node.$value;
    if (
      typeof value === "string" ||
      typeof value === "number" ||
      typeof value === "boolean"
    ) {
      out.push(`    --${path.join("-")}: ${String(value)};`);
    }
    return;
  }
  for (const [key, child] of Object.entries(node)) {
    if (key.startsWith("$")) continue;
    collectTokenVars(child!, [...path, key], out);
  }
}

function emitTokenLayer(tokens: JsonObject): string {
  const vars: string[] = [];
  collectTokenVars(tokens, [], vars);
  const body =
    vars.length === 0
      ? "  :root {\n  }"
      : `  :root {\n${vars.join("\n")}\n  }`;
  return `@layer loom.tokens {\n${body}\n}`;
}

type DeclBucket = {
  normal: string[];
  motion: string[];
};

function partitionDecls(
  style: JsonObject,
  ignoreReducedMotion: boolean,
): DeclBucket {
  const normal: string[] = [];
  const motion: string[] = [];
  for (const [key, value] of Object.entries(style)) {
    if (key.startsWith("_") || key.startsWith("$")) continue;
    if (typeof value !== "string" && typeof value !== "number") continue;
    const line = `  ${toKebab(key)}: ${String(value)};`;
    if (!ignoreReducedMotion && isMotionProp(key)) {
      motion.push(line);
    } else {
      normal.push(line);
    }
  }
  return { normal, motion };
}

function nestCondition(
  condition: LoomCondition,
  innerLines: string[],
): string[] {
  let lines = [...innerLines];
  if (condition.selector) {
    const sel = condition.selector.startsWith("&")
      ? condition.selector
      : `&${condition.selector}`;
    lines = [`  ${sel} {`, ...indent(lines, 2), `  }`];
  }
  if (condition.media) {
    lines = [`  @media ${condition.media} {`, ...indent(lines, 2), `  }`];
  }
  return lines;
}

/**
 * Emit declarations + nested conditions for one style object.
 * Motion props wrap in prefers-reduced-motion unless `$reducedMotion: "ignore"`.
 */
function emitStyleBody(
  style: JsonObject,
  contract: LoomContract,
): string[] {
  const ignoreReducedMotion = style.$reducedMotion === "ignore";
  const { normal, motion } = partitionDecls(style, ignoreReducedMotion);
  const lines: string[] = [...normal];

  if (motion.length > 0) {
    lines.push(`  @media (prefers-reduced-motion: no-preference) {`);
    lines.push(...indent(motion, 2));
    lines.push(`  }`);
  }

  for (const [key, value] of Object.entries(style)) {
    if (!key.startsWith("_") || !isPlainObject(value)) continue;
    const condId = key.slice(1);
    const condition = contract.conditions[condId];
    if (!condition) continue;
    const nested = emitStyleBody(value, contract);
    // nested body lines already have 2-space indent relative to a rule;
    // strip outer indent when re-nesting under condition
    const stripped = nested.map((l) =>
      l.startsWith("  ") ? l.slice(2) : l,
    );
    lines.push(...nestCondition(condition, indent(stripped, 2)));
  }

  return lines;
}

function asSelector(className: string): string {
  return `.${className}`;
}

function emitRule(selector: string, bodyLines: string[]): string {
  if (bodyLines.length === 0) {
    return `  ${selector} {\n  }`;
  }
  return `  ${selector} {\n${bodyLines.map((l) => `  ${l}`).join("\n")}\n  }`;
}

function emitPartRules(
  componentId: string,
  parts: JsonObject,
  contract: LoomContract,
  classForPart: (partId: string) => string,
): string[] {
  const rules: string[] = [];
  for (const [partId, style] of Object.entries(parts)) {
    if (!isPlainObject(style)) continue;
    const body = emitStyleBody(style, contract);
    rules.push(emitRule(classForPart(partId), body));
  }
  return rules;
}

function emitRecipeLayer(
  components: JsonObject,
  contract: LoomContract,
): string {
  const rules: string[] = [];

  for (const [componentId, recipe] of Object.entries(components)) {
    if (!isPlainObject(recipe)) continue;

    if (isPlainObject(recipe.base)) {
      rules.push(
        ...emitPartRules(componentId, recipe.base, contract, (partId) =>
          asSelector(partClassName(componentId, partId)),
        ),
      );
    }

    if (isPlainObject(recipe.variants)) {
      for (const [variantName, variantMap] of Object.entries(recipe.variants)) {
        if (!isPlainObject(variantMap)) continue;
        for (const [variantValue, parts] of Object.entries(variantMap)) {
          if (!isPlainObject(parts)) continue;
          const vClass = asSelector(
            variantClassName(componentId, variantName, variantValue),
          );
          rules.push(
            ...emitPartRules(componentId, parts, contract, (partId) => {
              // Variant classes apply alongside the part class; emit on the
              // variant selector for root, and combine for non-root parts.
              if (partId === "root") return vClass;
              return `${asSelector(partClassName(componentId, partId))}${vClass}`;
            }),
          );
        }
      }
    }
  }

  const body = rules.length === 0 ? "" : `\n${rules.join("\n\n")}\n`;
  return `@layer loom.recipes {${body}}`;
}

/**
 * Emit `loom.css` from a token-resolved design and the Loom contract.
 */
export function emitCss(design: JsonObject, contract: LoomContract): string {
  const tokens = isPlainObject(design.tokens) ? design.tokens : {};
  const components = isPlainObject(design.components) ? design.components : {};

  const layers = [
    "@layer loom.behavior, loom.tokens, loom.recipes, app;",
    "",
    "@layer loom.behavior {\n  /* behavioral */\n}",
    "",
    emitTokenLayer(tokens),
    "",
    emitRecipeLayer(components, contract),
    "",
  ];

  return layers.join("\n");
}
