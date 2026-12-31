import { Counter } from './lib/index.js';
import legacy from './lib/legacy.cjs';

export function run() {
  const c = new Counter(legacy.legacyAdd(1, 2));
  return c instanceof Counter ? c.inc().n : 0;
}
