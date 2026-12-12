declare module "culori" {
  export type Color = {
    mode: string;
    alpha?: number;
    [channel: string]: unknown;
  };

  export function parse(color: string): Color | undefined;
  export function wcagContrast(
    a: Color | string,
    b: Color | string,
  ): number;
}
