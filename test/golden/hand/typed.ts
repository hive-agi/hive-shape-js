/* Copyright header, kept byte for byte. */
export interface Store<T> {
  get(key: string): T | undefined;
  set(key: string, value: T): void;
}

export type Key = string | number;

export enum Mode {
  Read = 'read',
  Write = 'write',
}

@sealed
export class MemoryStore<T> implements Store<T> {
  private readonly data = new Map<string, T>();

  get(key: string): T | undefined {
    return this.data.get(key);
  }

  set(key: string, value: T): void {
    this.data.set(key, value);
  }
}

export function createStore<T>(): Store<T> {
  return new MemoryStore<T>();
}

declare function sealed(target: unknown): void;
