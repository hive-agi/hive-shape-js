import { readFile } from 'node:fs/promises';

export const LIMIT = 42;

export default function decode(buf) {
  return JSON.parse(buf.toString('utf8'));
}

export async function load(path) {
  const text = await readFile(path, 'utf8');
  return decode(Buffer.from(text));
}
