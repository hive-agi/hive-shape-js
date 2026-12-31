import { Base, Circle } from '@shapes';
import type { Shape } from './shapes';

const shapes: Shape[] = [new Circle(2)];

export function total(xs: Base[]): number {
  return xs.reduce((acc, s) => acc + s.area(), 0);
}

export const report = (): string => String(total(shapes as Base[]));
