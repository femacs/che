const assert = require("node:assert");
const sample = require("./sample");

const delay = process.argv.includes("--no-wait") ? 0 : 20000;

setTimeout(() => {
  assert.equal(sample.normalizeName("  Alpha   BETA "), "alpha beta");
}, delay);
