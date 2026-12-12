/** BEM-ish class for a component part (no leading `.`). */
export function partClassName(componentId: string, partId: string): string {
  if (partId === "root") return `ui-${componentId}`;
  return `ui-${componentId}__${partId}`;
}

/** Variant modifier class (no leading `.`). */
export function variantClassName(
  componentId: string,
  variantName: string,
  variantValue: string,
): string {
  return `ui-${componentId}--${variantName}-${variantValue}`;
}
