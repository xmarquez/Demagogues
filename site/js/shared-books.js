// Shared books (shared-books.qmd). The similarity chart compares separate models.
// Direct contrasts and their signed lists come from a different model for each pair.
"use strict";
{
const years = [...new Set(DB.design.map(d => d.year))].sort((a, b) => a - b);
const nouns = Object.keys(SITE.nouns.names);
const pairs = [["democracy", "liberty"], ["democracy", "freedom"], ["liberty", "freedom"]];
const samples = {intersection: "All three searches", democracy: "Democracy search", union: "Any search"};
const gapFields = {js_bits: "js_gap", cosine: "cosine_gap", overlap50: "overlap_gap"};
const between = DB.similarity.filter(r => r.comparison !== "within");
const axisHigh = (key, step) => Math.ceil(Math.max(...between.map(r => r[key])) / step) * step;
const scales = {
  js_bits: {lo: Math.floor(Math.min(...between.map(r => r.js_bits)) * 10) / 10, hi: 1, step: .1, digits: 1, yTitle: "Divergence (bits)"},
  cosine: {lo: 0, hi: axisHigh("cosine", .1), step: .1, digits: 1, yTitle: "Cosine similarity"},
  overlap50: {lo: 0, hi: axisHigh("overlap50", 3), step: 3, digits: 0, yTitle: "Shared words"}
};

function chart(id, year, series, scale) {
  const digits = scale.precision ?? (scale === scales.overlap50 ? 1 : 3);
  const value = (s, i) => fixed(s.values[i], digits);
  const summary = i => years[i] + "s · " + series.map(s => s.name + " " + value(s, i)).join(" · ");
  const lines = scale.zero ? [{values: years.map(() => 0), colour: "#555", minor: true, dashed: true}, ...series] : series;
  lineChart(id, {...scale, years, positions: years, selected: year, height: 270, xTitle: "Decade", series: lines,
    label: scale.yTitle + ". " + summary(years.indexOf(year)), tip: (_, i) => summary(i)});
  el(id + "Key").innerHTML = series.map(s => '<span><i class="swatch" style="background:' + s.colour + '"></i>' +
    s.name + " <b>" + value(s, years.indexOf(year)) + "</b></span>").join("");
}

function proximity(frame, year, metric, mask, comparison) {
  const all = el("overlay").checked;
  const field = gapFields[metric], rows = DB.gaps.filter(r => r.mask === mask && r.comparison === comparison);
  const selected = rows.find(r => r.frame === frame && r.year === year);
  const colours = Object.keys(samples);
  const series = colours.filter(f => all || f === frame).map(f => ({
    name: samples[f], colour: SITE.three[colours.indexOf(f)], minor: f !== frame,
    values: years.map(y => rows.find(r => r.frame === f && r.year === y)[field])
  })).sort((a,b) => Number(b.minor) - Number(a.minor));
  const step = metric === "overlap50" ? 2 : .05;
  const bound = Math.max(2, Math.ceil(Math.max(...DB.gaps.map(r => Math.abs(r[field]))) / step)) * step;
  const anchors = new Set(rows.filter(r => r.anchor).map(r => r.year));
  chart("gapChart", year, series, {lo: -bound, hi: bound, step, digits: step === 2 ? 0 : 2, zero: true,
    precision: step === 2 ? 2 : 3, shade: y => anchors.has(y) ? "pilot" : null,
    yTitle: {js_bits: "Difference (bits)", cosine: "Cosine difference", overlap50: "Difference (words)"}[metric]});
  const gap = selected[field];
  say("gapInfo", {decade: year + "s", sample: samples[frame], formula: plain("formula-" + metric),
    verdict: gap > 0 ? "Closer to freedom." : gap < 0 ? "Closer to liberty." : "Equal proximity.",
    gap: (gap > 0 ? "+" : "") + fixed(gap, step === 2 ? 2 : 4)});
  el("drawInfo").innerHTML = message(comparison);
  const seriesRows = rows.filter(r => r.frame === frame).sort((a,b) => a.year-b.year);
  const early = seriesRows.filter(r => !r.anchor && r.year <= 1930);
  const late = seriesRows.filter(r => !r.anchor && r.year >= 1950);
  const mean = a => fixed(a.reduce((v,r) => v + r[field],0)/a.length, step === 2 ? 2 : 4);
  const wins = a => a.filter(r => r[field] > 0).length;
  say("newResult", {early:mean(early),late:mean(late),earlyCount:wins(early),lateCount:wins(late)});
  const csv = ["decade,sample,mask,comparison,metric,gap_favouring_freedom,pilot,democracy_test_pages,sparse",
    ...seriesRows.map(r => [r.year,frame,mask,comparison,metric,r[field],r.anchor,r.democracy_hits,r.sparse].join(","))];
  el("gapDownload").href = "data:text/csv;charset=utf-8," + encodeURIComponent(csv.join("\r\n") + "\r\n");
  const sparse = rows.filter(r => r.sparse).map(r => r.year + "s (" + num(r.democracy_hits) + ")").join(", ");
  el("warning").hidden = !sparse || (!all && frame !== "union");
  el("warning").innerHTML = message("sparse", {periods: sparse});
}

function list(title, colour, words) {
  const entries = words?.map(r => '<div class="entry"><span>' + esc(r.word) + "</span><b>" + r.draws + "/5</b></div>").join("");
  return '<div class="card-list" style="--c:' + colour + '"><h4>' + title + "</h4>" + (entries || message("none")) + "</div>";
}

function show() {
  const frame = el("frame").value, year = +el("year").value, decade = year + "s";
  const [first, second] = el("pair").value.split(" "), metric = el("metric").value;
  const here = r => r.frame === frame && r.year === year;
  const across = (name, match) => years.map(y => DB[name].find(r => r.frame === frame && r.year === y && match(r)));
  const chosen = r => r.target === first && r.other === second;
  say("scope", {decade, eligible: num(DB.design.find(here).eligible)});
  const mask = el("hide").value, comparison = el("draws").value;
  proximity(frame, year, metric, mask, comparison);
  say("contrast", {first, second});
  say("headWords", {first, second, decade});
  say("headSingle", {decade});
  say("headStability", {decade});
  const endpoints = DB.performance.filter(here).reduce((n,r) => n + r.last_steps, 0);
  el("boundary").hidden = endpoints === 0;
  el("boundary").innerHTML = message("boundary", {count:endpoints});

  chart("similarity", year, pairs.map(([a, b], j) => ({
    name: cap(a) + " + " + b, colour: SITE.three[j], minor: a !== first || b !== second,
    values: across("similarity", r => r.target === a && r.other === b && r.mask === mask && r.comparison === comparison).map(r => r[metric])
  })), scales[metric]);
  el("direction").innerHTML = message(metric);

  const direct = across("performance", r => r.mask === "pair" && chosen(r));
  chart("auc", year, [
    {name: "All eligible pages", values: direct.map(r => r.roc), colour: SITE.two[0]},
    {name: "Within book", values: direct.map(r => r.book_auc), colour: SITE.two[1]}
  ], {lo: .5, hi: 1, step: .1, digits: 1, yTitle: "ROC AUC"});
  const d = direct[years.indexOf(year)];
  const overlap = DB.similarity.find(r => here(r) && chosen(r) && r.mask === mask && r.comparison === "matched").overlap50;
  say("readout", {decade, first, second, maskName: mask === "strict" ? "three word families" : "three spellings",
    first_pages: num(d.hits), second_pages: num(d.pages - d.hits),
    both_books: d.both_books, overlap: fixed(overlap, 1)});
  const key = (a, b) => [frame, year, a, b].join(" ");
  const side = (a, b) => list(message("leaning", {word: a}), SITE.nouns.colours[a], DB.leaders[key(a, b)]);
  el("terms").innerHTML = list(message("common"), "#555", DB.common[[frame,year,mask,first,second].join(" ")]) +
    side(first, second) + side(second, first);

  el("stabilityTable").innerHTML = table(["Noun", "Divergence (bits)", "Cosine similarity", "Shared top-50 words"],
    nouns.map(t => {
      const s = DB.similarity.find(r => here(r) && r.target === t && r.mask === mask && r.comparison === "within");
      return row([cap(t), fixed(s.js_bits), fixed(s.cosine), fixed(s.overlap50, 1)]);
    }));
  el("single").innerHTML = table(["Noun", "Test pages", "Positive rate", "AP · target", "AP · family", "AP · all three", "AP · all families", "AUC · all three"],
    nouns.map(t => {
      const get = mask => DB.performance.find(r => here(r) && r.target === t && r.mask === mask);
      const all = get("shared");
      return row([cap(t), num(all.pages), percent(all.prevalence), fixed(get("exact").ap),
        fixed(get("family").ap), fixed(all.ap), fixed(get("strict").ap), fixed(all.roc)]);
    }));
  el("transfer").innerHTML = table(["Source → Destination", "Test pages", "Positive rate", "Transfer AP", "Own AP", "Transfer AUC", "Own AUC"],
    DB.transfer.filter(r => here(r) && r.scope === el("scopeSel").value).map(r =>
      row([cap(r.source) + " → " + r.target, num(r.pages), percent(r.prevalence), fixed(r.ap), fixed(r.own_ap), fixed(r.roc), fixed(r.own_roc)])));
}

options("year", years.map(y => [y, y + "s"]), 1940);
for (const id of ["frame", "year", "pair", "metric", "scopeSel", "draws", "hide", "overlay"]) el(id).onchange = show;
for (const id of ["auc", "similarity", "gapChart"]) onYear(id, y => { el("year").value = y; show(); });
redraw(show);
show();
}
