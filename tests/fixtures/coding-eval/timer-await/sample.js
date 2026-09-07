function normalizeName(name) {
  return name.trim().toLowerCase().replace(/\s+/g, " ");
}

module.exports = { normalizeName };
