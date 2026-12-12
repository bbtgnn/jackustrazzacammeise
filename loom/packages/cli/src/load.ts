import { createRequire } from "node:module";
import { readFile } from "node:fs/promises";
import path from "node:path";
import {
  isPlainObject,
  merge,
  type JsonObject,
  type JsonValue,
} from "./merge.js";

const require = createRequire(import.meta.url);

/** Resolve an extends entry to an absolute path (package id or relative to `fromDir`). */
export function resolveExtends(entry: string, fromDir: string): string {
  if (entry.startsWith("@loom/")) {
    return require.resolve(`${entry}/design.json`);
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
