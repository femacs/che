"use strict";

const assert = require("node:assert/strict");
const { normalizeName } = require("./sample");

setTimeout(() => {
  assert.equal(normalizeName("  Ada   Lovelace  "), "Ada Lovelace");
  assert.equal(normalizeName(""), "");
  process.stdout.write("representative-session-ok\n");
}, 250);
