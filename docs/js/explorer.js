// Word explorer (index.qmd)
"use strict";
{
const {names, colours} = SITE.readers;
const readers = Object.keys(names), targets = Object.keys(SITE.words.names);
const years = [...new Set(DB.models.map(m => m.year))].sort((a, b) => a - b);
// `db` is the set of results on show: DB, or FAMILY1 or FAMILY2 when the related words are hidden
let db = DB, byKey;
const show = data => { db = data; byKey = new Map(db.models.map(m => [m.target + m.tag + m.year, m])); };
show(DB);
const group = t => SITE.words.groups.find(g => g.includes(t));
const patterns = Object.fromEntries(targets.map(t => [t, new RegExp(SITE.words.family[t].pattern)]));
const inFamily = (w, t = target) => patterns[t].test(w), hidden = () => db !== DB;

// The results with related words hidden are separate files, one per group, fetched the first time they are asked for
const familyFile = t => SITE.words.groups.indexOf(group(t)) + 1;
let wanted;
function loadFamily(t) {
  const s = document.createElement("script");
  s.src = "data/explorer-family-" + familyFile(t) + ".js";
  s.onload = () => selectTarget(wanted);
  s.onerror = () => {
    s.remove();
    el("family").value = "visible";
    selectTarget(wanted);
    el("notice").innerHTML = message("family-failed");
  };
  document.head.append(s);
}
// "all" counts readers. `solo` is the last single reader chosen, for the charts that need one.
let solo = "elastic", lastColour = "support";
let target, available = [], pins = [], pinSets = {}, limit = 18, cache = "", index, wordList, shownWords;

const model = (reader, year, word = target) => byKey.get(word + (reader === "all" ? "elastic" : reader) + year);
const year = () => +el("year").value, reader = () => el("reader").value;
const metricName = () => el("metric").selectedOptions[0].text;
const lookup = (y, t, p) => {
  if (t === "all") return listings(y, p);
  const [words, draws, rank, mass, top10, top25] = db.words[[target, y, t, p].join(" ")] || [[], [], [], [], [], []];
  return words.map((word, i) => ({word, draws: draws[i], rank: rank[i], mass: mass[i], 10: top10[i], 25: top25[i], 50: draws[i]}));
};

// Words that at least one reader lists: in its top 50 in at least three of five draws. Weights are on different scales, so
// they are left out. The order is most readers, then most draws, then best average rank.
function listings(y, p) {
  const found = new Map();
  for (const r of readers) for (const w of lookup(y, r, p)) if (w.draws >= 3) {
    if (!found.has(w.word)) found.set(w.word, {word: w.word, by: [], times: 0, ranks: 0});
    const f = found.get(w.word);
    f.by.push(r);
    f.times += w.draws;
    f.ranks += w.rank;
  }
  return [...found.values()].map(({word, by, times, ranks}) => {
    const rank = ranks / by.length;
    return {word, by, times, rank, draws: by.length, mass: by.length * 1e4 + times * 100 + 50 - rank};
  }).sort((a, b) => b.mass - a.mass);
}

function selectTarget(t) {
  wanted = t;
  const hide = el("family").value === "hidden", data = window["FAMILY" + familyFile(t)];
  if (hide && !data) { loadFamily(t); return; }
  const y = year() || 1830;
  if (target) pinSets[target] = pins;
  target = t;
  pins = pinSets[t] || group(t).filter(w => w !== t);
  show(hide ? data : DB);
  cache = "";
  limit = 18;
  available = years.filter(a => model("elastic", a));
  const nearest = available.reduce((a, b) => Math.abs(b - y) < Math.abs(a - y) ? b : a);
  options("year", available.map(a => [a, a + "s"]), nearest);
  for (const b of el("targetButtons").querySelectorAll("button")) {
    b.setAttribute("aria-pressed", b.dataset.target === t);
    b.classList.toggle("active", b.dataset.target === t);
  }
  document.querySelector("h1.title em").textContent = t;
  say("intro", {word: t});
  say("scope", {available: available.length, decades: years.length, volumes: num(available.reduce((n, a) => n + model("elastic", a).test_n, 0))});
  el("gapLegend").hidden = available.length === years.length;
  el("notice").innerHTML = available.includes(y) ? "" : message("unavailable", {Word: cap(t), decade: y + "s", nearest: nearest + "s"});
  render();
}

function performance() {
  const t = reader(), y = year(), k = el("metric").value, m = model(t, y);
  const all = [...DB.models, ...db.models].filter(d => group(target).includes(d.target)).map(d => d[k]), step = k === "loss" ? .05 : .1;
  const lo = k === "roc" ? Math.max(0, Math.floor(Math.min(...all) / step) * step) : 0;
  const hi = Math.ceil(Math.max(...all) / step) * step;
  el("prev").disabled = y === available[0];
  el("next").disabled = y === available.at(-1);
  lineChart("plot", {
    years, lo, hi, step, digits: k === "loss" ? 2 : 1, selected: y, height: 320, xTitle: "Decade", yTitle: metricName(),
    label: (t === "all" ? readers : [t]).map(r => names[r] + " in the " + y + "s, " + fixed(model(r, y)[k])).join(". "),
    shade: a => { const d = model(t, a); return !d ? "gap" : d.cap < 3000 ? "limited" : null; },
    series: (t === "all" ? readers : [...readers.filter(r => r !== t), t]).map(r => ({colour: colours[r], minor: r !== t, values: years.map(a => model(r, a)?.[k])})),
    tip: a => a + "s · " + (model(t, a) ? readers.map(r => names[r] + " " + fixed(model(r, a)[k])).join(" · ") : "Unavailable")
  });
  el("scores").innerHTML = readers.map(r => '<button type="button" data-model="' + r + '" aria-pressed="' + (r === t) + '" style="--reader:' + colours[r] +
    '"><i class="swatch" style="background:' + colours[r] + '"></i>' + names[r] + "<b>" + fixed(model(r, y)[k]) + "</b></button>").join("");
  say("sample", {cap: num(m.cap), hits: num(m.hits), pages: num(m.pages), books: m.test_n, word: target, kind: SITE.words.kind[target], rate: percent(m.hits / m.pages, 2)});
  el("metricnote").innerHTML = [
    message("metric-" + k, {word: target}), message("metric-average"),
    k === "ap" && t !== "all" ? message("metric-range", {reader: names[t], low: fixed(m.ap_min), high: fixed(m.ap_max), decade: y + "s"}) : ""
  ].join(" ");
}

function buildIndex() {
  const t = reader(), pos = el("pos").value;
  const key = [target, t, pos, hidden()].join(" ");
  if (cache === key) return;
  cache = key;
  index = new Map();
  for (const y of years) for (const r of lookup(y, t, pos)) {
    if (!index.has(r.word)) index.set(r.word, {word: r.word, byYear: {}, total: 0, max: -1});
    const w = index.get(r.word);
    w.byYear[y] = r;
    w.total += r.draws;
    if (r.mass > w.max) { w.peak = y; w.max = r.mass; }
  }
  wordList = [...index.values()].sort((a, b) => b.total - a.total || b.max - a.max);
  el("suggest").innerHTML = wordList.map(w => '<option value="' + esc(w.word) + '"></option>').join("");
}

function describe(word, y) {
  const r = index.get(word)?.byYear[y];
  if (reader() === "all") return r ? plain("tile-listed-all", {word, decade: y + "s", n: r.draws, readers: r.by.map(a => names[a]).join(", "), draws: r.times}) :
    plain("tile-unlisted-all", {word, decade: y + "s"});
  return r ? plain("tile-listed", {word, decade: y + "s", draws: r.draws, rank: r.rank, share: percent(r.mass, 2)}) :
    plain("tile-unlisted", {word, decade: y + "s"});
}

// All readers together can only be coloured by how many list a word
function matchColour(all) {
  const c = el("colour");
  if (c.disabled === all) return;
  if (all) lastColour = c.value;
  c.querySelector("[value=readers]").hidden = !all;
  c.value = all ? "readers" : lastColour;
  c.disabled = all;
}

function associations() {
  buildIndex();
  matchColour(reader() === "all");
  const y = year(), t = reader(), p = el("pos").value, order = el("rows").value, peaks = order.startsWith("peaks"), colour = el("colour").value;
  const all = t === "all";
  say("assocTitle", {reader: all ? plain("all-readers") : names[t], decade: y + "s"});
  el("why").innerHTML = [
    message("reader-" + t, {word: target}), message("tiles-" + colour), message(all ? "tiles-blank-all" : "tiles-blank"),
    hidden() ? message(SITE.words.family[target].note) : "",
    p === "ism" ? message("tiles-ism") + (all ? "" : " " + message("tiles-ism-share")) : ""
  ].join(" ");
  const kept = pins.filter(w => !(hidden() && inFamily(w)));
  const pool = (order === "decade" ? lookup(y, t, p).map(a => index.get(a.word)) : wordList).filter(a => !kept.includes(a.word));
  const chosen = pool.slice(0, limit);
  if (peaks) chosen.sort((a, b) => (order === "peaks" ? b.peak - a.peak : a.peak - b.peak) || b.total - a.total);
  shownWords = [...kept.map(w => index.get(w) || {word: w, byYear: {}, max: 0}), ...chosen];
  const top = Math.max(1e-10, ...shownWords.map(w => w.max));
  const value = r => !r ? null : colour === "mass" ? Math.sqrt(r.mass / top) : (r.draws - 1) / (all ? 3 : 4);
  el("key").innerHTML = colour === "mass" ? tileKey("0%", percent(top, 2), 9) : all ? tileKey("1", "4 readers", 4) : tileKey("1", "5 draws", 5);
  el("pins").innerHTML = kept.map(w => '<button type="button" class="btn btn-sm btn-outline-secondary" data-remove="' + esc(w) + '" title="Remove pinned word">' + esc(w) + " ×</button>").join("");
  let html = '<div class="line head"><span></span>' + years.map(a => '<button type="button" ' + (model(t, a) ? "" : "disabled ") + 'data-year="' + a +
    '" class="' + (a === y ? "chosen" : "") + '">' + a + "</button>").join("") + "</div>";
  for (const w of shownWords) {
    const word = esc(w.word);
    html += '<div class="line' + (kept.includes(w.word) ? " pinned" : "") + '"><button type="button" class="word" title="Pin or unpin ' + word + '" data-word="' + word + '">' + word + "</button>";
    for (const a of years) {
      if (!model(t, a)) { html += '<button type="button" class="gap" disabled title="No results for ' + a + 's" aria-label="' + a + 's unavailable"></button>'; continue; }
      const r = w.byYear[a];
      html += '<button type="button" class="cell' + (a === y ? " chosen" : "") + '" data-wordcell="' + word + '" data-year="' + a + '" tabindex="' + (a === y ? 0 : -1) +
        '" aria-label="' + esc(describe(w.word, a)) + '" style="' + tileStyle(value(r)) + '">' + (r && peaks && a === w.peak ? "◆" : "") + "</button>";
    }
    html += "</div>";
  }
  el("heat").innerHTML = html;
  el("hover").innerHTML = message("hover-help") + (peaks ? " " + message(all ? "hover-peaks-all" : "hover-peaks") : "");
  el("more").hidden = pool.length <= 18;
  el("more").textContent = limit < pool.length ? "Show more words" : "Show fewer words";
  say("compareTitle", {decade: y + "s"});
  el("lists").innerHTML = readers.map(r => '<div class="card-list" style="--c:' + colours[r] + '"><h4>' + names[r] + "</h4>" + lookup(y, r, p).slice(0, 12).map(w =>
    '<div class="entry"><button type="button" data-word="' + esc(w.word) + '" title="Follow ' + esc(w.word) + '">' + esc(w.word) + "</button><b>" + w.draws + "/5</b></div>").join("") + "</div>").join("");
}

// Average number of top-k words shared by readers a and b. prepare.R lists the ten pairs row by row.
const depths = ["10", "25", "50"];
function sharedCount(y, a, b, k) {
  const [i, j] = [readers.indexOf(a), readers.indexOf(b)].sort((x, z) => x - z);
  return db.agreement[[target, y, el("pos").value].join(" ")]?.[depths.indexOf(k)][i * 4 - i * (i - 1) / 2 + j - i];
}

function agreement() {
  const y = year(), t = solo, k = el("depth").value, p = el("pos").value, decade = y + "s";
  const others = readers.filter(r => r !== t);
  say("agreeIntro", {k, reader: names[t]});
  say("agreeTitle", {reader: names[t], decade});
  lineChart("agreePlot", {
    years, lo: 0, hi: +k, step: k / 5, digits: 0, selected: y, height: 300, xTitle: "Decade", yTitle: "Words in common, of " + k,
    label: others.map(r => plain("agree-tip", {decade, reader: names[t], other: names[r], n: fixed(sharedCount(y, t, r, k), 1), k})).join(". "),
    shade: a => { const d = model(t, a); return !d ? "gap" : d.cap < 3000 ? "limited" : null; },
    series: [t, ...others].map(r => ({colour: colours[r], minor: r === t, dashed: r === t, values: years.map(a => sharedCount(a, t, r, k))})),
    tip: a => a + "s · " + [...others.map(r => names[r] + " " + fixed(sharedCount(a, t, r, k), 1)), plain("agree-self", {n: fixed(sharedCount(a, t, t, k), 1)})].join(" · ")
  });
  el("agreeScores").innerHTML = readers.map(r => '<button type="button" data-model="' + r + '" aria-pressed="' + (r === t) + '" style="--reader:' + colours[r] +
    '"><i class="swatch" style="background:' + colours[r] + '"></i>' + names[r] + "<b>" + (r === t ? plain("agree-self", {n: fixed(sharedCount(y, t, r, k), 1)}) : fixed(sharedCount(y, t, r, k), 1)) + "</b></button>").join("");
  const shortest = db.agreement[[target, y, p].join(" ")]?.[3] || [];
  const short = readers.map((r, i) => shortest[i] < k ? names[r] + " " + shortest[i] : "").filter(Boolean).join(", ");
  el("agreeNote").innerHTML = [
    message("agree-average"), message("agree-size"), t === "elastic" || t === "svm" ? message("agree-linear") : "",
    p === "all" ? "" : message("agree-type", {type: el("pos").selectedOptions[0].text.toLowerCase()}),
    short ? message("agree-short", {decade, k, lists: short}) + (k === "10" ? "" : " " + message("agree-top10")) : ""
  ].join(" ");

  // Which words the readers share: listed means in the top k in at least three of five draws
  say("sharedTitle", {decade});
  say("sharedNote", {k, word: target});
  const found = new Map();
  for (const r of readers) for (const w of lookup(y, r, p)) if (w[k] >= 3) {
    if (!found.has(w.word)) found.set(w.word, {word: w.word, by: [], rank: 0});
    const f = found.get(w.word);
    f.by.push(r);
    f.rank += w.rank;
  }
  const group = (title, words, dots) => "<div><b>" + title + " <span>" + words.length + "</span></b><p>" + (words.sort((a, b) => a.rank / a.by.length - b.rank / b.by.length).map(w =>
    '<button type="button" data-word="' + esc(w.word) + '" title="' + esc(w.by.map(r => names[r]).join(", ")) + '">' + esc(w.word) +
    (dots ? w.by.map(r => '<i class="swatch" style="background:' + colours[r] + '"></i>').join("") : "") + "</button>").join("") || message("shared-none")) + "</p></div>";
  const all = [...found.values()];
  el("sharedWords").innerHTML = [4, 3, 2].map(n => group(message("shared-" + n), all.filter(w => w.by.length === n), n < 4)).join("") +
    readers.map(r => group(message("shared-1", {reader: names[r]}), all.filter(w => w.by.length === 1 && w.by[0] === r))).join("");
}

function comparison() {
  const y = year(), k = el("metric").value, t = solo, near = group(target);
  el("comparison").innerHTML = table([y + "s · " + metricName(), "Test pages", "Positive rate", ...Object.values(names)], near.map(w => {
    const m = model("elastic", y, w);
    return '<tr class="' + (w === target ? "active" : "") + '"><th>' + SITE.words.names[w] + "</th>" + (m ? "<td>" + num(m.pages) + "</td><td>" + percent(m.hits / m.pages, 2) +
      "</td>" + readers.map(r => "<td>" + fixed(model(r, y, w)[k]) + "</td>").join("") : '<td colspan="6">Unavailable</td>') + "</tr>";
  }));
  const pairs = near.flatMap(to => near.filter(from => from !== to && !(hidden() && inFamily(from, to))).map(from => [from, to]));
  if (!pairs.length) {
    el("pairNote").innerHTML = message("pairs-hidden");
    el("pairs").innerHTML = "";
    return;
  }
  el("pairNote").innerHTML = message(t === "tree" ? "pairs-tree" : "pairs-linear", {reader: names[t]});
  let html = '<div class="line head"><span class="word">Predictor → Target</span>' + years.map(a => '<button type="button" data-column="' + a + '" class="' + (a === y ? "chosen" : "") + '"' +
    (available.includes(a) ? "" : " disabled") + ">" + a + "</button>").join("") + "</div>";
  for (const [from, to] of pairs) {
    html += '<div class="line"><span class="word">' + from + " → <b>" + to + "</b></span>";
    for (const a of years) {
      if (!model(t, a, to)) { html += '<button type="button" disabled class="gap" title="Unavailable" aria-label="Unavailable"></button>'; continue; }
      const listed = db.words[[to, a, t, "all"].join(" ")], n = listed?.[1][listed[0].indexOf(from)] || 0;
      const tip = a + "s · " + from + " predicting " + to + " · " + n + "/5 draws";
      html += '<button type="button" data-jump="' + to + '" data-predictor="' + from + '" data-column="' + a + '" class="cell' + (a === y ? " chosen" : "") + '" style="' +
        tileStyle(n ? (n - 1) / 4 : null) + '" title="' + tip + '" aria-label="' + tip + '">' + (n || "") + "</button>";
    }
    html += "</div>";
  }
  el("pairs").innerHTML = html;
}

function render() {
  if (reader() !== "all") solo = reader();
  performance();
  associations();
  agreement();
  comparison();
}
function jump(y) {
  if (!available.includes(+y)) return;
  el("notice").textContent = "";
  el("year").value = y;
  render();
}
function pin(word, remove = false) {
  pins = remove ? pins.filter(x => x !== word) : [word, ...pins.filter(x => x !== word)].slice(0, 8);
  associations();
  el("notice").innerHTML = remove ? "" : hidden() && inFamily(word) ? message(SITE.words.family[target].note) :
    message(index.has(word) ? "pin-found" : "pin-missing", {word});
}
// The address remembers the noun, e.g. index.html#view-liberty
const route = () => {
  const t = location.hash.replace(/^#(view-)?/, "");
  if (targets.includes(t) && t !== target) selectTarget(t);
};

el("targetButtons").innerHTML = SITE.words.groups.map(g => '<div class="btn-group">' + g.map(t =>
  '<button type="button" class="btn btn-sm btn-outline-primary" data-target="' + t + '">' + SITE.words.names[t] + "</button>").join("") + "</div>").join(" ");
el("targetButtons").onclick = e => {
  const t = e.target.dataset.target;
  if (t) { selectTarget(t); location.hash = "view-" + t; }
};
el("family").onchange = () => selectTarget(target);
for (const id of ["scores", "agreeScores"]) el(id).onclick = e => {
  const b = e.target.closest("[data-model]");
  if (!b) return;
  solo = b.dataset.model;
  // Comparing readers further down the page leaves "All readers" on in the word map
  if (id === "scores" || reader() !== "all") el("reader").value = solo;
  render();
};
for (const id of ["plot", "agreePlot"]) onYear(id, jump);
el("prev").onclick = () => jump(available[available.indexOf(year()) - 1]);
el("next").onclick = () => jump(available[available.indexOf(year()) + 1]);
el("heat").onclick = e => {
  const d = e.target.dataset;
  if (d.year) jump(d.year);
  if (d.word) pin(d.word, pins.includes(d.word));
};
const readout = e => { const d = e.target.dataset; if (d.wordcell) el("hover").textContent = describe(d.wordcell, +d.year); };
el("heat").addEventListener("mouseover", readout);
el("heat").addEventListener("focusin", readout);
el("heat").onkeydown = e => {
  if (!e.target.dataset.wordcell) return;
  const step = {ArrowLeft: "previousElementSibling", ArrowRight: "nextElementSibling"}[e.key];
  if (!step) return;
  let next = e.target[step];
  while (next?.disabled) next = next[step];
  if (next?.dataset.wordcell) { e.preventDefault(); next.focus(); }
};
el("pins").onclick = e => { if (e.target.dataset.remove) pin(e.target.dataset.remove, true); };
for (const id of ["lists", "sharedWords"]) el(id).onclick = e => {
  const word = e.target.closest("[data-word]")?.dataset.word;
  if (word) { pin(word); el("assocTitle").scrollIntoView(); }
};
el("depth").onchange = agreement;
el("query").onsubmit = e => {
  e.preventDefault();
  const word = el("search").value.trim().toLowerCase();
  if (!/^\p{L}+$/u.test(word)) { el("notice").innerHTML = message("one-word"); return; }
  pin(word);
  el("search").value = "";
};
el("more").onclick = () => { limit = el("more").textContent.includes("fewer") ? 18 : limit + 20; associations(); };
el("pairs").onclick = e => {
  const {jump: to, column, predictor} = e.target.dataset;
  if (!column) return;
  if (to) {
    selectTarget(to);
    location.hash = "view-" + to;
    el("pos").value = "all";
    pins = [predictor, ...pins.filter(w => w !== predictor)].slice(0, 8);
  }
  jump(column);
  if (to) el("assocTitle").scrollIntoView();
};
el("download").onclick = () => {
  const all = reader() === "all";
  const rows = ["target,reader,pos,word,decade," + (all ? "readers_listing_of_4,draws_top50_those_readers,mean_of_their_median_ranks" :
    "draws_top50,median_rank_when_listed,mean_share_zero_if_unlisted")];
  for (const w of shownWords) for (const y of years) {
    const r = w.byYear[y], known = available.includes(y);
    rows.push([target, reader(), el("pos").value, w.word, y, known ? r?.draws || 0 : "",
      ...(all ? [known ? r?.times || 0 : "", r?.rank ?? ""] : [r?.rank ?? "", known ? r?.mass || 0 : ""])].join(","));
  }
  const a = document.createElement("a");
  a.href = URL.createObjectURL(new Blob([rows.join("\n")], {type: "text/csv;charset=utf-8"}));
  a.download = target + (hidden() ? "-related-hidden" : "") + "-" + reader() + "-" + el("pos").value + ".csv";
  a.click();
  setTimeout(() => URL.revokeObjectURL(a.href), 1000);
};
options("reader", [...Object.entries(names), ["all", plain("all-readers")]], "elastic");
for (const id of ["year", "reader", "metric", "pos", "rows", "colour"]) el(id).onchange = () => {
  if (id === "rows") limit = 18;
  el("notice").textContent = "";
  render();
};
window.addEventListener("hashchange", route);
redraw(() => { performance(); agreement(); });
route();
if (!target) selectTarget("democracy");
}
