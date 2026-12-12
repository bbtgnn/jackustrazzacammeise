export type JsonPrimitive = string | number | boolean | null;
export type JsonValue = JsonPrimitive | JsonObject | JsonValue[];
export type JsonObject = { [key: string]: JsonValue };

export function isPlainObject(value: unknown): value is JsonObject {
  return typeof value === "object" && value !== null && !Array.isArray(value);
}

/**
 * Deep-merge `override` onto `base`.
 * - `"$replace": true` on an object replaces that subtree (flag stripped from result)
 * - `null` deletes the key
 */
export function merge(base: JsonValue, override: JsonValue): JsonValue {
  if (!isPlainObject(base) || !isPlainObject(override)) {
    return override;
  }

  if (override.$replace === true) {
    const { $replace: _flag, ...rest } = override;
    return rest;
  }

  const result: JsonObject = { ...base };
  for (const [key, value] of Object.entries(override)) {
    if (value === null) {
      delete result[key];
      continue;
    }
    const existing = result[key];
    if (isPlainObject(existing) && isPlainObject(value)) {
      result[key] = merge(existing, value);
    } else {
      result[key] = value;
    }
  }
  return result;
}
