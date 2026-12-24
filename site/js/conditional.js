// Conditional prediction (conditional.qmd)
"use strict";
{
const methods = {pooled: "Shared word weights", separate: "Trained with the term", absent: "Trained without the term", interaction: "Shared + interactions"};
const terms = ["marx", "aristotle", "tocqueville", "liberty", "freedom", "equality", "class", "socialism", "education", "church"];
const human = t => ["marx", "aristotle", "tocqueville"].includes(t) ? cap(t) : t;
const signed = x => (x > 0 ? "+" : "") + (x !== 0 && Math.abs(x) < .0005 ? x.toPrecision(2) : fixed(x));
const periods = [...new Set(DB.context.map(d => d.year))].sort((a, b) => a - b);

function show() {
  const y = +el("period").value, t = el("condition").value, mask = el("mask").value, w = human(t);
  const all = DB.context.filter(x => x.term === t && x.mask === mask);
  const get = (a, k) => all.find(r => r.year === a && r.method === k);
  const s = get(y, "pooled");
  say("ctitle", {term: w, decade: y + "s"});
  el("caseBody").hidden = !s;
  el("caseInfo").innerHTML = s ? message("case", {
    term: w, test_pos: num(s.test_pos), test_pages: num(s.test_pages), rate: percent(s.prevalence, 2), records: num(s.test_records),
    train_pos: num(s.train_pos), train_neg: num(s.train_neg)
  }) : message("case-missing");
  if (s) {
    el("caseScores").innerHTML = table(["Method", "Average precision", "Change vs shared", "95% bootstrap interval"], Object.keys(methods).map(k => {
      const a = get(y, k), base = k === "pooled";
      return "<tr><th>" + methods[k] + "</th><td>" + fixed(a.ap) + '</td><td class="' + (a.lo > 0 ? "gain" : a.hi < 0 ? "drop" : "") + '">' + (base ? "—" : signed(a.delta)) +
        "</td><td>" + (base ? "—" : signed(a.lo) + " to " + signed(a.hi)) + "</td></tr>";
    }));
    const lists = {separate: "With " + w, absent: "Without " + w, change: "Stronger with " + w, decrease: "Weaker with " + w};
    el("clists").innerHTML = Object.keys(lists).map((k, i) => {
      const [words, weights] = DB.terms[[mask, y, t, k].join(" ")] || [[], []];
      return '<div class="card-list" style="--c:' + SITE.four[i] + '"><h4>' + lists[k] + "</h4>" + (words.slice(0, 12).map((a, j) =>
        '<div class="entry"><span>' + esc(a) + "</span><b>" + signed(weights[j]) + "</b></div>").join("") || "No nonzero weights") + "</div>";
    }).join("");
  }
  el("ctable").innerHTML = table(["Decade", "Positive pages", "Shared", "With term", "Without term", "Interactions"], periods.map(a => {
    const entry = get(a, "pooled");
    return '<tr class="' + (a === y ? "active" : "") + '"><th><button type="button" data-period="' + a + '">' + a + "s</button></th><td>" + (entry ? percent(entry.prevalence, 2) : "Insufficient data") +
      "</td>" + Object.keys(methods).map(k => "<td>" + fixed(get(a, k)?.ap) + "</td>").join("") + "</tr>";
  }));
}

options("period", periods.map(y => [y, y + "s"]), 1970);
options("condition", terms.map(t => [t, human(t)]), "marx");
for (const id of ["period", "condition", "mask"]) el(id).onchange = show;
el("ctable").onclick = e => {
  if (!e.target.dataset.period) return;
  el("period").value = e.target.dataset.period;
  show();
  el("ctitle").scrollIntoView();
};
show();
}
