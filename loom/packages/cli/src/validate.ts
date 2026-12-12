import { Ajv, type ErrorObject, type ValidateFunction } from "ajv";
import contractJson from "@loom/contract/contract.json" with { type: "json" };
import { buildSchema, type LoomContract } from "./schema.js";

export { buildSchema, type JsonSchema, type LoomContract } from "./schema.js";

export type ValidateOk = { ok: true };
export type ValidateFail = { ok: false; errors: string[] };
export type ValidateResult = ValidateOk | ValidateFail;

const contract = contractJson as LoomContract;

let cachedValidate: ValidateFunction | undefined;

function getValidator(): ValidateFunction {
  if (cachedValidate !== undefined) return cachedValidate;
  const schema = buildSchema(contract);
  const ajv = new Ajv({ allErrors: true, strict: false });
  const validate = ajv.compile(schema);
  cachedValidate = validate;
  return validate;
}

function formatError(err: ErrorObject): string {
  const path = err.instancePath || "/";
  const missing =
    err.keyword === "additionalProperties"
      ? String((err.params as { additionalProperty?: string }).additionalProperty ?? "")
      : "";
  if (missing) {
    return `${path}: unknown property "${missing}" (${err.message ?? err.keyword})`;
  }
  return `${path}: ${err.message ?? err.keyword}`;
}

/**
 * Validate a merged design against the Ajv schema derived from the contract.
 * Rejects unknown component / part / condition keys.
 */
export function validateDesign(merged: unknown): ValidateResult {
  const validate = getValidator();
  const ok = validate(merged);
  if (ok) return { ok: true };
  const errors = (validate.errors ?? []).map(formatError);
  return { ok: false, errors };
}
