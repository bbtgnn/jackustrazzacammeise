import { readFile } from "node:fs/promises";
import path from "node:path";
import { fileURLToPath } from "node:url";
import {
  isPlainObject,
  merge,
  type JsonObject,
  type JsonValue,
} from "./merge.js";

const PACKAGE_ROOT = path.resolve(
  path.dirname(fileURLToPath(import.meta.url)),
  "..",
);

const PRESET_IDS: Record<string, string> = {
  "@loom/preset-default": path.join(
    PACKAGE_ROOT,
    "fixtures/preset-default/design.json",
  ),
};

/** Resolve an extends entry to an absolute path (relative to `fromDir` or known preset). */
export function resolveExtends(entry: string, fromDir: string): string {
  const preset = PRESET_IDS[entry];
  if (preset !== undefined) {
    return preset;
  }
  return path.resolve(fromDir, entry);
}

async function readJson(filePath: string): Promise<JsonValue> {
  const text = await readFile(filePath, "utf8");
  return JSON.parse(text) as JsonValue;
}

/**
 * Load a design.json, recursively resolving `extends` left-to-right and
 * deep-merging the file's own fields on top. The `extends` key is stripped.
 */
export async function loadDesign(filePath: string): Promise<JsonObject> {
  const absolute = path.resolve(filePath);
  const raw = await readJson(absolute);
  if (!isPlainObject(raw)) {
    throw new Error(`Design file must be a JSON object: ${absolute}`);
  }

  const fromDir = path.dirname(absolute);
  const { extends: extendsField, ...own } = raw;

  let merged: JsonObject = {};

  if (extendsField !== undefined) {
    const entries = Array.isArray(extendsField)
      ? extendsField
      : [extendsField];
    for (const entry of entries) {
      if (typeof entry !== "string") {
        throw new Error(`extends entries must be strings in ${absolute}`);
      }
      const parentPath = resolveExtends(entry, fromDir);
      const parent = await loadDesign(parentPath);
      merged = merge(merged, parent) as JsonObject;
    }
  }

  return merge(merged, own) as JsonObject;
}
