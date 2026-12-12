export type LoomCondition = {
  kind?: string;
  media?: string;
  selector?: string;
};

export type LoomContract = {
  conditions: Record<string, LoomCondition>;
  components: Record<string, { parts: Record<string, unknown> }>;
};

export type JsonSchema = Record<string, unknown>;

/**
 * Derive an Ajv JSON Schema from the Loom contract.
 * Enforces known component ids, part keys per component, and condition
 * keys as `_` + contract camelCase id (e.g. `_focusVisible`).
 */
export function buildSchema(contract: LoomContract): JsonSchema {
  const conditionProps: Record<string, JsonSchema> = {};
  for (const id of Object.keys(contract.conditions)) {
    conditionProps[`_${id}`] = { $ref: "#/$defs/style" };
  }

  const style: JsonSchema = {
    type: "object",
    properties: {
      ...conditionProps,
      $reducedMotion: { const: "ignore" },
    },
    patternProperties: {
      // CSS declaration keys (camelCase or kebab); not conditions / $-keys
      "^[a-zA-Z].*$": { type: ["string", "number"] },
    },
    additionalProperties: false,
  };

  const componentSchemas: Record<string, JsonSchema> = {};
  for (const [componentId, component] of Object.entries(contract.components)) {
    const partProps: Record<string, JsonSchema> = {};
    for (const partId of Object.keys(component.parts)) {
      partProps[partId] = { $ref: "#/$defs/style" };
    }
    const partsMap: JsonSchema = {
      type: "object",
      properties: partProps,
      additionalProperties: false,
    };

    componentSchemas[componentId] = {
      type: "object",
      properties: {
        base: partsMap,
        variants: {
          type: "object",
          additionalProperties: {
            type: "object",
            additionalProperties: partsMap,
          },
        },
        // compoundVariants omitted until emit/lint support them (reject if present)
        defaults: {
          type: "object",
          additionalProperties: { type: "string" },
        },
      },
      additionalProperties: false,
    };
  }

  return {
    $schema: "http://json-schema.org/draft-07/schema#",
    type: "object",
    properties: {
      tokens: {},
      // themes omitted until token overlays are implemented (reject if present)
      components: {
        type: "object",
        properties: componentSchemas,
        additionalProperties: false,
      },
    },
    additionalProperties: false,
    $defs: { style },
  };
}
