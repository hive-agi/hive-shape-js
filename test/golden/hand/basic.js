#!/usr/bin/env node
// A CommonJS module with a shebang, a directive prologue and JSDoc.
'use strict';

/**
 * Add two numbers.
 *
 * @param {number} a
 * @param {number} b
 */
function add(a, b) {
  return a + b;
}

/* Block comment between declarations. */
const VERSION = '1.0.0';

class Greeter {
  constructor(name) {
    this.name = name;
  }

  greet() {
    return `hi ${this.name}`;
  }

  static of(name) {
    return new Greeter(name);
  }
}

module.exports = { add, VERSION, Greeter };
