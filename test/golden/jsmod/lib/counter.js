/** Counts up. "Counter" in a string is not a site. */
export class Counter {
  constructor(start = 0) {
    this.n = start;
  }
  inc() {
    this.n += 1;
    return this;
  }
}

export class LoudCounter extends Counter {
  inc() {
    // Counter in a comment is not a site
    return super.inc();
  }
}
