// Shared books (shared-books.qmd). The similarity chart compares separate models.
// Direct contrasts and their signed lists come from a different model for each pair.
"use strict";
{
const years = [...new Set(DB.design.map(d => d.year))].sort((a, b) => a - b);
const nouns = Object.keys(SITE.nouns.names);
const pairs = [["democracy", "liberty"], ["democracy", "freedom"], ["liberty", "freedom"]];
const scales = {
  js_bits: {lo: .5, hi: 1, step: .1, digits: 1, yTitle: "Divergence (bits)"},
  cosine: {lo: 0, hi: .5, step: .1, digits: 1, yTitle: "Cosine similarity"},
  overlap50: {lo: 0, hi: 15, step: 3, digits: 0, yTitle: "Shared words"}
};

function chart(id, year, series, scale) {
  const digits = scale === scales.overlap50 ? 1 : 3;
  const value = (s, i) => fixed(s.values[i], digits);
  const summary = i => years[i] + "s · " + series.map(s => s.name + " " + value(s, i)).join(" · ");
  lineChart(id, {...scale, years, positions: years, selected: year, height: 270, xTitle: "Decade", series,
    label: scale.yTitle + ". " + summary(years.indexOf(year)), tip: (_, i) => summary(i)});
  el(id + "Key").innerHTML = series.map(s => '<span><i class="swatch" style="background:' + s.colour + '"></i>' +
    s.name + " <b>" + value(s, years.indexOf(year)) + "</b></span>").join("");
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
  el("warning").hidden = frame !== "union";
  el("warning").innerHTML = message("sparse");
  say("contrast", {first, second});
  say("headWords", {first, second, decade});
  say("headSingle", {decade});

  chart("similarity", year, pairs.map(([a, b], j) => ({
    name: cap(a) + " + " + b, colour: SITE.three[j], minor: a !== first || b !== second,
    values: across("similarity", r => r.target === a && r.other === b).map(r => r[metric])
  })), scales[metric]);
  el("direction").innerHTML = message(metric);

  const direct = across("performance", r => r.mask === "pair" && chosen(r));
  chart("auc", year, [
    {name: "All eligible pages", values: direct.map(r => r.roc), colour: SITE.two[0]},
    {name: "Within book", values: direct.map(r => r.book_auc), colour: SITE.two[1]}
  ], {lo: .5, hi: 1, step: .1, digits: 1, yTitle: "ROC AUC"});
  const d = direct[years.indexOf(year)];
  const overlap = DB.similarity.find(r => here(r) && chosen(r)).overlap50;
  say("readout", {decade, first, second, first_pages: num(d.hits), second_pages: num(d.pages - d.hits),
    both_books: d.both_books, overlap: fixed(overlap, 1)});
  const key = (a, b) => [frame, year, a, b].join(" ");
  const side = (a, b) => list(message("leaning", {word: a}), SITE.nouns.colours[a], DB.leaders[key(a, b)]);
  el("terms").innerHTML = list(message("common"), "#555", DB.common[key(first, second)]) +
    side(first, second) + side(second, first);

  el("single").innerHTML = table(["Noun", "Test pages", "Positive rate", "AP · target", "AP · family", "AP · all three", "AUC · all three"],
    nouns.map(t => {
      const get = mask => DB.performance.find(r => here(r) && r.target === t && r.mask === mask);
      const all = get("shared");
      return row([cap(t), num(all.pages), percent(all.prevalence), fixed(get("exact").ap),
        fixed(get("family").ap), fixed(all.ap), fixed(all.roc)]);
    }));
  el("transfer").innerHTML = table(["Source → Destination", "Test pages", "Positive rate", "Transfer AP", "Own AP", "Transfer AUC", "Own AUC"],
    DB.transfer.filter(r => here(r) && r.scope === el("scopeSel").value).map(r =>
      row([cap(r.source) + " → " + r.target, num(r.pages), percent(r.prevalence), fixed(r.ap), fixed(r.own_ap), fixed(r.roc), fixed(r.own_roc)])));
}

options("year", years.map(y => [y, y + "s"]), 1940);
for (const id of ["frame", "year", "pair", "metric", "scopeSel"]) el(id).onchange = show;
for (const id of ["auc", "similarity"]) onYear(id, y => { el("year").value = y; show(); });
redraw(show);
show();
}
