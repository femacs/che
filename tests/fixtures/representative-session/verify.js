"use strict";

const assert = require("node:assert/strict");
const { normalizeName } = require("./sample");

const delay = Number.parseInt(process.argv[2] || "250", 10);
if (!Number.isInteger(delay) || delay < 0 || delay > 60000) {
  throw new Error("delay must be an integer between 0 and 60000 milliseconds");
}

setTimeout(() => {
  assert.equal(normalizeName("  Ada   Lovelace  "), "Ada Lovelace");
  assert.equal(normalizeName(""), "");
  process.stdout.write("representative-session-ok\n");
}, delay);
