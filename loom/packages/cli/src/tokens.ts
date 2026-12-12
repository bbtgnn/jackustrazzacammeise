import { isPlainObject, type JsonObject, type JsonValue } from "./merge.js";

const REF_RE = /\{([a-zA-Z0-9_.-]+)\}/g;

/** Look up a DTCG `$value` leaf at a dotted path under `tokens`. */
function lookupTokenValue(tokens: JsonObject, path: string): string {
  const parts = path.split(".");
  let cur: JsonValue = tokens;
  for (const part of parts) {
    if (!isPlainObject(cur) || !(part in cur)) {
      throw new Error(`Missing token ref: {${path}}`);
    }
    cur = cur[part]!;
  }
  if (!isPlainObject(cur) || !("$value" in cur)) {
    throw new Error(`Missing token ref: {${path}}`);
  }
  const value = cur.$value;
  if (typeof value !== "string" && typeof value !== "number" && typeof value !== "boolean") {
    throw new Error(`Missing token ref: {${path}}`);
  }
  return String(value);
}

function resolveString(value: string, tokens: JsonObject): string {
  return value.replace(REF_RE, (_match, path: string) =>
    lookupTokenValue(tokens, path),
  );
}

function resolveValue(value: JsonValue, tokens: JsonObject): JsonValue {
  if (typeof value === "string") {
    return resolveString(value, tokens);
  }
  if (Array.isArray(value)) {
    return value.map((item) => resolveValue(item, tokens));
  }
  if (isPlainObject(value)) {
    const out: JsonObject = {};
    for (const [k, v] of Object.entries(value)) {
      out[k] = resolveValue(v, tokens);
    }
    return out;
  }
  return value;
}

/**
 * Replace `{token.path}` refs in recipe string values with DTCG `$value`
 * leaves from `design.tokens`. Non-ref strings stay as CSS literals.
 * Throws on missing refs.
 */
export function resolveTokens(design: JsonObject): JsonObject {
  const tokens = isPlainObject(design.tokens) ? design.tokens : {};
  const result: JsonObject = { ...design };

  if (isPlainObject(design.components)) {
    result.components = resolveValue(design.components, tokens) as JsonObject;
  }

  return result;
}
