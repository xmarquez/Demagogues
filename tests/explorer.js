// From the project root after rendering, run: node tests/explorer.js [folder, default docs]
// Runs the word explorer's scripts on the rendered page, without a browser. It steps through every word, decade, reader and
// word type, with related words visible and hidden, and compares what the page shows with the data.
"use strict";
const assert = require("node:assert/strict");
const fs = require("node:fs");
const vm = require("node:vm");
const folder = (process.argv[2] || "docs") + "/";
const read = file => fs.readFileSync(folder + file, "utf8");
const html = read("index.html"), nodes = {};
class Option { constructor(text, value) { this.text = text; this.value = String(value); } }
class Select {
  constructor(items) { this.items = items; this.current = items[0]?.value; }
  set innerHTML(x) { this.items = []; this.current = undefined; }
  add(o) { this.items.push(o); this.current ??= o.value; }
  get value() { return this.current ?? ""; }
  set value(v) { v = String(v); assert(this.items.some(o => o.value === v), "no option " + v); this.current = v; }
  get selectedOptions() { return this.items.filter(o => o.value === this.current); }
  querySelector() { return {}; }
}
function get(id) {
  if (nodes[id]) return nodes[id];
  const m = html.match(new RegExp('<(\\w+)[^>]* id="' + id + '"[^>]*>([\\s\\S]*?)</\\1>')) || html.match(new RegExp('<(input)[^>]* id="' + id + '"()'));
  assert(m, "no element " + id);
  if (m[1] === "select") return nodes[id] = new Select([...m[2].matchAll(/<option value="([^"]*)"[^>]*>([^<]*)/g)].map(o => new Option(o[2], o[1])));
  return nodes[id] = {innerHTML: m[2], clientWidth: 800, value: "", dataset: {}, classList: {add() {}, toggle() {}},
    addEventListener() {}, querySelectorAll: () => [], setAttribute() {}, scrollIntoView() {}};
}
const title = {}, saved = [];
const context = vm.createContext({
  console: {warn: s => assert.fail(s)}, Option, setTimeout() {}, clearTimeout() {}, location: {hash: ""}, addEventListener() {},
  Blob: class { constructor(parts) { saved.push(parts.join("")); } }, URL: {createObjectURL: () => "", revokeObjectURL() {}},
  document: {
    getElementById: get,
    createElement: () => ({click() {}}),
    head: {append(s) { vm.runInContext(read(s.src), context); s.onload(); }},
    querySelector(selector) {
      const key = selector.match(/data-key="([^"]+)"/)?.[1];
      if (!key) return title;
      const m = html.match(new RegExp('<span data-key="' + key + '">([\\s\\S]*?)</span>'));
      return m && {innerHTML: m[1], textContent: m[1].replace(/<[^>]+>/g, "")};
    }
  }
});
context.window = context;
for (const file of ["data/defaults.js", "data/explorer.js", "js/common.js", "js/explorer.js"]) vm.runInContext(read(file), context, {filename: file});
const SITE = context.SITE, texts = ["intro", "scope", "sample", "metricnote", "why", "assocTitle", "comparison", "pairNote", "pairs",
  "hover", "heat", "pins", "lists", "agreeIntro", "agreeNote", "sharedTitle", "sharedNote", "sharedWords", "plot", "agreePlot"];
const pick = (id, value) => { get(id).value = value; get(id).onchange(); };
let views = 0;
function check(word, hidden) {
  const data = hidden ? context["FAMILY" + (SITE.words.groups.findIndex(g => g.includes(word)) + 1)] : context.DB, year = get("year").value, reader = get("reader").value, pos = get("pos").value;
  const where = [word, hidden, year, reader, pos].join(" ");
  for (const id of texts) assert(!/undefined|NaN|\{\w+\}/.test(get(id).innerHTML), where + " " + id);
  const m = data.models.find(d => d.target === word && d.year === +year && d.tag === "elastic");
  assert(get("sample").innerHTML.includes(m.hits.toLocaleString("en") + " of " + m.pages.toLocaleString("en")), where);
  assert(get("sample").innerHTML.includes(SITE.words.kind[word]), where);
  for (const r of Object.keys(SITE.readers.names)) {
    const first = data.words[[word, year, r, pos].join(" ")]?.[0][0];
    if (first) assert(get("lists").innerHTML.includes('data-word="' + first + '"'), where + " " + first);
  }
  if (hidden) {
    const pattern = new RegExp(SITE.words.family[word].pattern);
    for (const m of (get("lists").innerHTML + get("heat").innerHTML + get("sharedWords").innerHTML).matchAll(/data-word="([^"]*)"/g))
      assert(!pattern.test(m[1]), where + " shows " + m[1]);
    assert.equal(get("pairs").innerHTML === "", word.startsWith("authorit"), where);
  }
  assert.equal(get("comparison").innerHTML.match(/<tr class/g).length, 3, where);
  views++;
}
for (const word of Object.keys(SITE.words.names)) for (const state of ["visible", "hidden"]) {
  get("targetButtons").onclick({target: {dataset: {target: word}}});
  pick("family", state);
  assert.equal(title.textContent, word);
  const years = get("year").items.map(o => o.value);
  for (const pos of ["all", "nn", "jj", "vb", "ism"]) for (const reader of ["elastic", "svm", "bayes", "tree", "all"]) {
    pick("pos", pos);
    pick("reader", reader);
    // Every decade in the main view, and the first, middle and last in the others
    for (const y of pos === "all" ? years : [years[0], years[years.length >> 1], years.at(-1)]) { pick("year", y); check(word, state === "hidden"); }
  }
  for (const metric of ["f1", "roc", "loss", "ap"]) { pick("metric", metric); check(word, state === "hidden"); }
  for (const rows of ["peaks", "peaks-early", "consistent", "decade"]) { pick("rows", rows); check(word, state === "hidden"); }
  get("download").onclick();
  assert(saved.at(-1).split("\n").length > 32 && !/undefined|NaN/.test(saved.at(-1)));
}
pick("family", "visible");
console.log("Word explorer: " + views + " views checked for " + Object.keys(SITE.words.names).length + " words.");
