/** Anything with an area. */
export interface Shape {
  area(): number;
  readonly name: string;
}

/** The base every concrete Shape extends. */
export abstract class Base implements Shape {
  abstract area(): number;
  get name(): string {
    return "Base is a word inside a string, not a site";
  }
  describe(): string {
    // Base in a comment is not a site either
    return `${this.name}: ${this.area()}`;
  }
}
