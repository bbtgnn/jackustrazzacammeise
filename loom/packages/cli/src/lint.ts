import { parse, wcagContrast } from "culori";
import {
  isPlainObject,
  merge,
  type JsonObject,
  type JsonValue,
} from "./merge.js";
import type { LoomContract } from "./schema.js";

export type LintResult = { errors: string[] };

const AA_NORMAL_TEXT = 4.5;

function partInteractive(
  contract: LoomContract,
  componentId: string,
  partId: string,
): boolean {
  const component = contract.components[componentId];
  if (!component) return false;
  const part = component.parts[partId];
  return isPlainObject(part) && part.interactive === true;
}

/** Opaque, parseable CSS color — skip transparent / currentColor / unresolved. */
function asOpaqueColor(value: unknown): string | undefined {
  if (typeof value !== "string") return undefined;
  const trimmed = value.trim();
  if (!trimmed || trimmed.includes("{")) return undefined;
  const lower = trimmed.toLowerCase();
  if (
    lower === "transparent" ||
    lower === "currentcolor" ||
    lower === "inherit" ||
    lower === "initial" ||
    lower === "unset" ||
    lower === "revert" ||
    lower === "revert-layer"
  ) {
    return undefined;
  }
  const color = parse(trimmed);
  if (!color) return undefined;
  if (color.alpha !== undefined && color.alpha < 1) return undefined;
  return trimmed;
}

type VariantAxis = { name: string; values: string[] };

function variantAxes(recipe: JsonObject): VariantAxis[] {
  if (!isPlainObject(recipe.variants)) return [];
  const axes: VariantAxis[] = [];
  for (const [name, map] of Object.entries(recipe.variants)) {
    if (!isPlainObject(map)) continue;
    axes.push({ name, values: Object.keys(map) });
  }
  return axes;
}

/** Cartesian product of variant value picks (one value per axis). */
function variantCombinations(
  axes: VariantAxis[],
): Array<Record<string, string>> {
  if (axes.length === 0) return [{}];
  let combos: Array<Record<string, string>> = [{}];
  for (const axis of axes) {
    const next: Array<Record<string, string>> = [];
    for (const combo of combos) {
      for (const value of axis.values) {
        next.push({ ...combo, [axis.name]: value });
      }
    }
    combos = next;
  }
  return combos;
}

function partsUsedInRecipe(recipe: JsonObject): Set<string> {
  const used = new Set<string>();
  if (isPlainObject(recipe.base)) {
    for (const partId of Object.keys(recipe.base)) used.add(partId);
  }
  if (isPlainObject(recipe.variants)) {
    for (const map of Object.values(recipe.variants)) {
      if (!isPlainObject(map)) continue;
      for (const parts of Object.values(map)) {
        if (!isPlainObject(parts)) continue;
        for (const partId of Object.keys(parts)) used.add(partId);
      }
    }
  }
  return used;
}

/**
 * Merge base part style with the selected variant part styles (design-extends
 * merge already applied; this is recipe variant combination merge).
 */
function mergedPartStyle(
  recipe: JsonObject,
  partId: string,
  combo: Record<string, string>,
): JsonObject {
  const basePart = isPlainObject(recipe.base) ? recipe.base[partId] : undefined;
  let style: JsonValue = basePart ?? {};
  if (!isPlainObject(style)) style = {};

  if (isPlainObject(recipe.variants)) {
    for (const [axisName, value] of Object.entries(combo)) {
      const axis = recipe.variants[axisName];
      if (!isPlainObject(axis)) continue;
      const parts = axis[value];
      if (!isPlainObject(parts)) continue;
      const overlay = parts[partId];
      if (isPlainObject(overlay)) {
        style = merge(style, overlay);
      }
    }
  }

  return isPlainObject(style) ? style : {};
}

function comboLabel(combo: Record<string, string>): string {
  const entries = Object.entries(combo);
  if (entries.length === 0) return "base";
  return entries.map(([k, v]) => `${k}=${v}`).join(",");
}

function lintContrast(
  componentId: string,
  recipe: JsonObject,
  errors: string[],
): void {
  const axes = variantAxes(recipe);
  const combos = variantCombinations(axes);
  const partIds = partsUsedInRecipe(recipe);

  for (const partId of partIds) {
    for (const combo of combos) {
      const style = mergedPartStyle(recipe, partId, combo);
      const fg = asOpaqueColor(style.color);
      const bg = asOpaqueColor(style.background ?? style.backgroundColor);
      if (!fg || !bg) continue;

      const ratio = wcagContrast(fg, bg);
      if (ratio < AA_NORMAL_TEXT) {
        errors.push(
          `contrast: ${componentId}.${partId} (${comboLabel(combo)}) ` +
            `color/background ratio ${ratio.toFixed(2)} < ${AA_NORMAL_TEXT}`,
        );
      }
    }
  }
}

function lintFocusVisible(
  componentId: string,
  recipe: JsonObject,
  contract: LoomContract,
  errors: string[],
): void {
  const axes = variantAxes(recipe);
  const combos = variantCombinations(axes);
  const partIds = partsUsedInRecipe(recipe);

  for (const partId of partIds) {
    if (!partInteractive(contract, componentId, partId)) continue;

    for (const combo of combos) {
      const style = mergedPartStyle(recipe, partId, combo);
      if (!isPlainObject(style._focusVisible)) {
        errors.push(
          `focus: ${componentId}.${partId} (${comboLabel(combo)}) ` +
            `missing _focusVisible`,
        );
      }
    }
  }
}

/**
 * A11y lint pass on a token-resolved design.
 * - Contrast: every recipe-producible color+background pair (variant combos)
 *   must meet WCAG AA 4.5:1; skip unresolved/non-color.
 * - Focus: every contract interactive part present in a recipe must define
 *   `_focusVisible` on the merged part style.
 * Motion wrapping is enforced in CSS emit — not duplicated here.
 *
 * Themes: not in MVP schema; default tokens only until overlays ship.
 */
export function lintDesign(
  resolvedDesign: JsonObject,
  contract: LoomContract,
): LintResult {
  const errors: string[] = [];
  const components = resolvedDesign.components;
  if (!isPlainObject(components)) return { errors };

  for (const [componentId, recipe] of Object.entries(components)) {
    if (!isPlainObject(recipe)) continue;
    lintContrast(componentId, recipe, errors);
    lintFocusVisible(componentId, recipe, contract, errors);
  }

  return { errors };
}
