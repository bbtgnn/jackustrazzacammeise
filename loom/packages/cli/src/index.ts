/** @loom/cli public API */
export {
  merge,
  isPlainObject,
  type JsonObject,
  type JsonPrimitive,
  type JsonValue,
} from "./merge.js";
export { partClassName, variantClassName } from "./class-names.js";
export { loadDesign, resolveExtends } from "./load.js";
export {
  buildSchema,
  validateDesign,
  type JsonSchema,
  type LoomContract,
  type ValidateFail,
  type ValidateOk,
  type ValidateResult,
} from "./validate.js";
export { resolveTokens } from "./tokens.js";
export { lintDesign, type LintResult } from "./lint.js";
export { emitCss, toKebab } from "./emit-css.js";
export { emitElmTheme, toPascalCase } from "./emit-elm.js";
export {
  check,
  compile,
  gen,
  runPipeline,
  type CompileArtifacts,
  type CompileOk,
  type CompileResult,
  type ElmArtifact,
  type PipelineFail,
  type PipelineOk,
  type PipelineResult,
} from "./compile.js";
