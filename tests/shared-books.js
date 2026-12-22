// From the project root after rendering, run: node tests/shared-books.js
// Exercise the shipped scripts and the rendered Quarto templates without external packages.
"use strict";
const assert = require("node:assert/strict");
const fs = require("node:fs");
const vm = require("node:vm");
const read = file => fs.readFileSync("docs/" + file, "utf8");
const html = read("shared-books.html");
const nodes = {};
function get(id) {
  if (nodes[id]) return nodes[id];
  const m = html.match(new RegExp('<(\\w+) id="' + id + '"[^>]*>([\\s\\S]*?)</\\1>'));
  assert(m, id);
  const innerHTML = m[2];
  return nodes[id] = {innerHTML, classList: {add() {}}, add() {}, clientWidth: 530,
    value: innerHTML.match(/<option value="([^"]+)"/)?.[1]};
}
const context = vm.createContext({
  console: {warn: s => assert.fail(s)}, Option: class {}, addEventListener() {},
  document: {
    getElementById: get,
    querySelector(selector) {
      const key = selector.match(/data-key="([^"]+)"/)[1];
      const m = html.match(new RegExp('<span data-key="' + key + '">([^<]+)</span>'));
      assert(m, key);
      return {innerHTML: m[1], textContent: m[1]};
    }
  }
});
context.window = context;
for (const [, file] of html.matchAll(/<script src="((?:js|data)\/[^"]+\.js)"/g)) {
  vm.runInContext(read(file), context, {filename: file});
}
const db = context.DB;
assert.equal(nodes.frame.value, "intersection");
assert.equal(nodes.metric.value, "js_bits");
assert.equal(+nodes.year.value, 1940);
assert.match(nodes.terms.innerHTML, /fraternity/);
assert.match(nodes.terms.innerHTML, /equality/);
assert.match(nodes.terms.innerHTML, /academic/);
assert.match(nodes.similarityKey.innerHTML, /0\.632/);
let count = 0;
for (const pair of db.performance.filter(r => r.mask === "pair")) {
  const {frame, year, target, other} = pair;
  const here = r => r.frame === frame && r.year === year;
  for (const metric of ["js_bits", "cosine", "overlap50"]) {
    for (const scopeSel of ["all", "source_absent"]) {
      const values = {frame, year, metric, scopeSel, pair: target + " " + other};
      for (const [key, value] of Object.entries(values)) {
        if (key !== "year") assert(nodes[key].innerHTML.includes('value="' + value + '"'));
        nodes[key].value = String(value);
      }
      nodes.similarity.clientWidth = scopeSel === "all" ? 300 : 560;
      nodes.metric.onchange();
      assert.equal(nodes.warning.hidden, frame !== "union");
      for (const id of ["similarity", "auc", "scope", "contrast", "readout", "headWords", "headSingle", "terms", "direction", "single", "transfer"]) {
        assert(nodes[id].innerHTML.length > 20, id);
        assert.doesNotMatch(nodes[id].innerHTML, /undefined|NaN|Infinity|null|\{\w+\}/);
      }
      assert.match(nodes.headWords.innerHTML, new RegExp(target + ".*" + other + ".*" + year));
      for (const s of db.similarity.filter(here)) {
        assert(nodes.similarityKey.innerHTML.includes(s[metric].toFixed(metric === "overlap50" ? 1 : 3)));
      }
      for (const v of [pair.roc, pair.book_auc]) assert(nodes.aucKey.innerHTML.includes(v.toFixed(3)));
      for (const p of db.performance.filter(r => here(r) && r.mask !== "pair")) assert(nodes.single.innerHTML.includes(p.ap.toFixed(3)));
      const transfers = db.transfer.filter(r => here(r) && r.scope === scopeSel);
      assert.equal(transfers.length, 6);
      for (const t of transfers) assert(nodes.transfer.innerHTML.includes(t.ap.toFixed(3)));
      count++;
    }
  }
}
assert.equal(count, 324);
for (const [id, year] of [["similarity", 1830], ["auc", 2000]]) {
  nodes[id].onclick({target: {closest: () => ({dataset: {year: String(year)}})}});
  assert.equal(+nodes.year.value, year);
  assert(nodes.headWords.innerHTML.includes(year + "s"));
}
console.log("Passed " + count + " Shared books states and both chart selections.");
