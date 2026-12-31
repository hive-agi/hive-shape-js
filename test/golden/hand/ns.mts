namespace Outer {
  export const tag = 'outer';

  export function inner(x: number): number {
    return x * 2;
  }
}

declare module 'wildcard/*' {
  const value: unknown;
  export default value;
}

export = Outer;
