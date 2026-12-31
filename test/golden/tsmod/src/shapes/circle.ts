import { Base } from './shape';
import scale from '@util/math';

export class Circle extends Base {
  constructor(private readonly r: number) {
    super();
  }
  area(): number {
    return scale(Math.PI * this.r * this.r, 1);
  }
}

export function isBase(x: unknown): x is Base {
  return x instanceof Base;
}
