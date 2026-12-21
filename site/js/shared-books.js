// Shared books (shared-books.qmd)
"use strict";
{
const years = [...new Set(DB.design.map(d => d.year))].sort((a, b) => a - b), targets = Object.keys(SITE.nouns.names);
const colours = SITE.nouns.colours;

function chart(id, series, o) {
  const y = +el("year").value;
  lineChart(id, {years, positions: years, selected: y, height: 270, xTitle: "Decade", label: o.yTitle + " by decade", series,
    tip: (a, i) => a + "s · " + series.map(s => s.name + " " + fixed(s.values[i])).join(" · "), ...o});
  el(id + "Key").innerHTML = series.map(s => '<span><i class="swatch" style="background:' + s.colour + '"></i>' + s.name + " <b>" +
    fixed(s.values[years.indexOf(y)], o.shown || 3) + "</b></span>").join("");
}

function show() {
  const frame = el("frame").value, y = +el("year").value, [a, b] = el("pair").value.split(" ");
  const scope = el("scopeSel").value, k = +el("k").value, mode = el("mode").value, decade = y + "s", i = years.indexOf(y);
  const here = r => r.frame === frame && r.year === y;
  const across = (name, check) => years.map(a => DB[name].find(r => r.frame === frame && r.year === a && check(r)));
  say("scope", {decade, eligible: num(DB.design.find(here).eligible)});

  const pairs = across("performance", r => r.mask === "pair" && r.target === a && r.other === b);
  const similar = across("similarity", r => r.target === a && r.other === b);
  chart("auc", [{name: "All pages", values: pairs.map(r => r.roc)}, {name: "Within book", values: pairs.map(r => r.book_auc)}]
    .map((s, j) => ({...s, colour: SITE.two[j]})), {lo: .5, hi: 1, step: .1, digits: 1, yTitle: "ROC AUC"});
  chart("cos", [["democracy", "liberty"], ["democracy", "freedom"], ["liberty", "freedom"]].map(([t, u], j) => ({
    name: cap(t) + " + " + u, colour: SITE.three[j], values: across("similarity", r => r.target === t && r.other === u).map(r => r.cosine)
  })), {lo: 0, hi: .6, step: .1, digits: 1, yTitle: "Cosine similarity"});
  const d = pairs[i];
  say("readout", {decade, first: a, second: b, first_pages: num(d.hits), second_pages: num(d.pages - d.hits), both_books: d.both_books,
    overlap: fixed(similar[i].overlap50, 1), divergence: fixed(similar[i].js_bits)});

  say("headWords", {decade});
  el("terms").innerHTML = [[a, b], [b, a]].map(([u, v]) => '<div class="card-list" style="--c:' + colours[u] + '"><h4>' + message("leaning", {word: u}) + "</h4>" +
    ((DB.leaders[[frame, y, u, v].join(" ")] || []).map(r => '<div class="entry"><span>' + esc(r.word) + "</span><b>" + r.draws + "/5</b></div>").join("") || message("no-words")) + "</div>").join("");

  say("headSingle", {decade});
  el("single").innerHTML = table(["Noun", "Test pages", "Positive rate", "AP · hide one", "AP · hide all", "AUC · hide all"], targets.map(t => {
    const get = mask => DB.performance.find(r => here(r) && r.target === t && r.mask === mask), all = get("shared");
    return row([cap(t), num(all.pages), percent(all.prevalence), fixed(get("exact").ap), fixed(all.ap), fixed(all.roc)]);
  }));
  el("transfer").innerHTML = table(["Source → Destination", "Positive rate", "Transfer AP", "Own AP", "Transfer AUC", "Own AUC"],
    DB.transfer.filter(r => here(r) && r.scope === scope).map(r =>
      row([cap(r.source) + " → " + r.target, percent(r.prevalence), fixed(r.ap), fixed(r.own_ap), fixed(r.roc), fixed(r.own_roc)])));

  const chosen = r => r.k === k && r.mode === mode;
  chart("diversity", targets.map(t => ({name: cap(t), colour: colours[t], values: across("diversity", r => chosen(r) && r.target === t).map(r => r.effective)})),
    {lo: 1, hi: k, step: (k - 1) / 5, digits: 1, shown: 2, yTitle: "Effective groups"});
  const stable = DB.stability.find(r => r.k === k);
  say("stability", {groups: k, ari: fixed(stable.ari), low: fixed(stable.low), high: fixed(stable.high), omitted: num(stable.omitted_test)});
  el("divStats").innerHTML = table([decade, "Contributing books", "Positive pages", "Effective groups", "95% interval"], targets.map(t => {
    const v = DB.diversity.find(r => here(r) && chosen(r) && r.target === t);
    return row([cap(t), num(v.books), num(v.pages), fixed(v.effective, 2), fixed(v.low, 2) + " – " + fixed(v.high, 2)]);
  }));
  say("themeYear", {decade});
  const shares = DB.shares.filter(r => here(r) && chosen(r));
  el("themes").innerHTML = table(["Group", ...targets.map(cap), "Distinctive training words"], DB.groups.filter(g => g.k === k).map(g =>
    "<tr><th>" + g.group + "</th>" + targets.map(t => {
      const p = percent(shares.find(r => r.group === g.group && r.target === t).share);
      return '<td class="share" style="--p:' + p + '">' + p + "</td>";
    }).join("") + "<td>" + esc(g.terms) + "</td></tr>"));
}

options("year", years.map(y => [y, y + "s"]), 1830);
for (const id of ["frame", "year", "pair", "mode", "k", "scopeSel"]) el(id).onchange = show;
for (const id of ["auc", "cos", "diversity"]) onYear(id, y => { el("year").value = y; show(); });
redraw(show);
show();
}
