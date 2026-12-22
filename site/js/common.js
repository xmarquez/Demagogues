// Shared by all the interactive pages. The wording lives in the .qmd files, the colours in defaults.R.
"use strict";
const el = id => document.getElementById(id);
const cap = s => s[0].toUpperCase() + s.slice(1);
const esc = x => String(x).replaceAll("&", "&amp;").replaceAll("<", "&lt;").replaceAll(">", "&gt;").replaceAll('"', "&quot;");
const num = x => x.toLocaleString("en");
const fixed = (x, digits = 3) => x == null ? "—" : x.toFixed(digits);
const percent = (x, digits = 1) => (100 * x).toFixed(digits) + "%";

// Sentences with {placeholders}, written in the .qmd files
const fill = (text, values, clean) => text.replace(/\{(\w+)\}/g, (all, key) => {
  if (values && key in values) return clean(values[key]);
  console.warn("No value for " + all + " in: " + text);
  return all;
});
const templates = {};
function say(id, values = {}) {
  templates[id] ??= el(id).innerHTML;
  el(id).innerHTML = fill(templates[id], values, esc);
  el(id).classList.add("ready");
}
const source = key => {
  const node = document.querySelector('.messages [data-key="' + key + '"]');
  if (!node) throw new Error("The .messages block has no entry with key=\"" + key + "\"");
  return node;
};
const message = (key, values) => fill(source(key).innerHTML, values, esc);
const plain = (key, values) => fill(source(key).textContent, values, String);

const table = (head, rows) => '<table class="table table-sm"><thead><tr>' + head.map(h => "<th>" + h + "</th>").join("") +
  "</tr></thead><tbody>" + rows.join("") + "</tbody></table>";
const row = cells => "<tr>" + cells.map((c, i) => i ? "<td>" + c + "</td>" : "<th>" + c + "</th>").join("") + "</tr>";
const options = (id, items, selected) => {
  el(id).innerHTML = "";
  for (const [value, label] of items) el(id).add(new Option(label, value));
  el(id).value = selected;
};

// The tile colours in defaults.R on [0, 1], with black or white text, whichever is easier to read on them
const tile = f => SITE.tiles[Math.round(100 * Math.min(1, Math.max(0, f)))];
const luminance = hex => [.2126, .7152, .0722].reduce((sum, weight, i) => {
  const c = parseInt(hex.slice(1 + 2 * i, 3 + 2 * i), 16) / 255;
  return sum + weight * (c <= .04045 ? c / 12.92 : ((c + .055) / 1.055) ** 2.4);
}, 0);
const tileStyle = f => f == null ? "" : "background:" + tile(f) + ";color:" + (luminance(tile(f)) > .179 ? "#000" : "#fff");
const tileKey = (low, high, steps) => low + Array.from({length: steps}, (_, i) =>
  '<i class="swatch square" style="background:' + tile(i / (steps - 1)) + '"></i>').join("") + high;

// A line chart in the manner of theme_bw(). Redrawn at the width of its container, so text keeps its size.
function lineChart(id, o) {
  const W = Math.max(290, Math.round(el(id).clientWidth || 800)), H = o.height || 300;
  const left = 54, right = W - 8, top = 8, bottom = H - 46;
  const at = o.positions || o.years.map((_, i) => i), span = at.at(-1) - at[0];
  const X = i => left + (right - left) * (.025 + .95 * (at[i] - at[0]) / span);
  const Y = v => bottom - (bottom - top) * (.04 + .92 * (v - o.lo) / (o.hi - o.lo));
  const edge = i => i < 0 ? left : i >= at.length - 1 ? right : (X(i) + X(i + 1)) / 2;
  const chosen = o.years.indexOf(o.selected);
  const zone = (i, extra) => '<rect x="' + edge(i - 1) + '" y="' + top + '" width="' + (edge(i) - edge(i - 1)) + '" height="' + (bottom - top) + '" ' + extra + "/>";
  let svg = '<svg role="img" aria-label="' + esc(o.label) + '" height="' + H + '" viewBox="0 0 ' + W + " " + H + '"><defs><pattern id="' + id +
    '-gap" width="7" height="7" patternUnits="userSpaceOnUse"><path d="M0 7 L7 0" stroke="#d0d0d0"/></pattern></defs>';
  o.years.forEach((y, i) => {
    const shade = o.shade?.(y);
    if (shade) svg += zone(i, 'fill="' + (shade === "gap" ? "url(#" + id + "-gap)" : "#e5e5e5") + '"');
  });
  // Year labels: the selected decade always, others where they fit
  const shown = [chosen];
  o.years.forEach((_, i) => { if (shown.every(j => Math.abs(X(i) - X(j)) >= 42)) shown.push(i); });
  const ticks = Math.round((o.hi - o.lo) / o.step);
  for (let i = 0; i <= ticks; i++) {
    const v = o.lo + i * o.step;
    svg += '<path d="M' + left + " " + Y(v) + " H" + right + '" stroke="#ebebeb"/><path d="M' + (left - 4) + " " + Y(v) + " H" + left +
      '" stroke="#333"/><text x="' + (left - 7) + '" y="' + (Y(v) + 4) + '" text-anchor="end">' + v.toFixed(o.digits) + "</text>";
  }
  for (const i of shown) {
    svg += '<path d="M' + X(i) + " " + top + " V" + bottom + '" stroke="#ebebeb"/><path d="M' + X(i) + " " + bottom + ' v4" stroke="#333"/>' +
      '<text x="' + X(i) + '" y="' + (bottom + 17) + '" text-anchor="middle"' + (i === chosen ? ' font-weight="700"' : "") + ">" + o.years[i] + "</text>";
  }
  svg += '<path d="M' + X(chosen) + " " + top + " V" + bottom + '" stroke="#333" stroke-dasharray="4 3"/>';
  for (const s of o.series) {
    const points = s.values.map((v, i) => v == null ? null : [X(i), Y(v)]);
    svg += '<path fill="none" stroke="' + s.colour + '" stroke-width="' + (s.minor ? 1.5 : 2.6) + '" stroke-opacity="' + (s.minor ? .7 : 1) + (s.dashed ? '" stroke-dasharray="6 4' : "") + '" d="' +
      points.map((p, i) => p ? (points[i - 1] ? "L" : "M") + p.join(" ") : "").join(" ") + '"/>';
    points.forEach((p, i) => {
      if (p && (!s.minor || i === chosen || (!points[i - 1] && !points[i + 1])))
        svg += '<circle cx="' + p[0] + '" cy="' + p[1] + '" r="' + (i === chosen ? 5 : 3) + '" fill="' + s.colour + '"/>';
    });
  }
  svg += '<rect x="' + left + '" y="' + top + '" width="' + (right - left) + '" height="' + (bottom - top) + '" fill="none" stroke="#333"/>' +
    '<text class="title" x="' + (left + right) / 2 + '" y="' + (H - 8) + '" text-anchor="middle">' + esc(o.xTitle) + "</text>" +
    '<text class="title" transform="translate(13 ' + (top + bottom) / 2 + ') rotate(-90)" text-anchor="middle">' + esc(o.yTitle) + "</text>";
  o.years.forEach((y, i) => {
    const usable = o.series.some(s => s.values[i] != null);
    svg += "<g" + (usable ? ' data-year="' + y + '"' : "") + "><title>" + esc(o.tip(y, i)) + "</title>" + zone(i, 'class="zone"') + "</g>";
  });
  el(id).innerHTML = svg + "</svg>";
}
const onYear = (id, action) => {
  el(id).onclick = e => { const g = e.target.closest("[data-year]"); if (g) action(+g.dataset.year); };
};

// Redraw when the window changes size
function redraw(action) {
  let timer, width = window.innerWidth;
  window.addEventListener("resize", () => {
    if (window.innerWidth === width) return;
    width = window.innerWidth;
    clearTimeout(timer);
    timer = setTimeout(action, 120);
  });
}
