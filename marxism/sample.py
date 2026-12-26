"""Draw the rows for the hand checks in protocol.md. Usage: py marxism/sample.py POOL PRIVATE

Writes three tables to PRIVATE/checks: every listed author with the catalogue headings they matched, 100 random matched
books by Marxists, and 100 about Marxism. Also lists every general author who was matched.
"""
import csv
import gzip
import random
import re
import sys
import unicodedata
from collections import Counter, defaultdict
from pathlib import Path

sys.path.insert(0, str(Path(__file__).parent))
from match import main_title  # noqa: E402

SEED = 20261224
N = 100


def rows(f):
    return csv.DictReader(f, delimiter="\t", quoting=csv.QUOTE_NONE)


def save(path, head, data):
    with open(path, "w", newline="", encoding="utf8") as f:
        w = csv.writer(f, delimiter="\t", lineterminator="\n")
        w.writerow(head)
        w.writerows(data)


pool, private = sys.argv[1], Path(sys.argv[2])
out = private / "checks"
out.mkdir(exist_ok=True)
authors = list(rows(open(Path(__file__).with_name("authors.tsv"), encoding="utf8")))
patterns = [(a["author"], re.compile(a["heading"])) for a in authors]
chosen = list(csv.DictReader(open(private / "matches.csv", encoding="utf8")))
ids = {r[k] for r in chosen for k in ("htid", "match_htid")}
seen, book, heads, titles = {}, {}, defaultdict(Counter), defaultdict(dict)
with gzip.open(pool, "rt", encoding="utf8", errors="replace") as f:
    for r in rows(f):
        a = re.sub(r"\s+", " ", unicodedata.normalize("NFC", r["author"])).strip()
        if a not in seen:
            seen[a] = next((n for n, p in patterns if p.search(a)), None)
        if seen[a]:
            heads[seen[a]][a.rstrip(" .,")] += 1
            titles[seen[a]].setdefault(main_title(r["title"]), r["title"])
        if r["htid"] in ids:
            book[r["htid"]] = r

rng = random.Random(SEED)
save(out / "authors.tsv", ["author", "list", "ruler", "english", "headings", "volumes", "works", "examples"],
     [(a["author"], a["list"], a["ruler"], a["english"], " | ".join(f"{h} ({n})" for h, n in heads[a["author"]].most_common()),
       sum(heads[a["author"]].values()), len(titles[a["author"]]),
       " | ".join(t[:70] for t in rng.sample(sorted(titles[a["author"]].values()), min(3, len(titles[a["author"]])))))
      for a in authors])
for group in ("by", "about"):
    x = sorted({(r["period"], r["author"], r["htid"]) for r in chosen if r["group"] == group and r["set"] == "match"})
    save(out / (group + ".tsv"), ["period", "listed_as", "htid", "year", "heading", "title"],
         [(p, a, h, book[h]["year"], book[h]["author"], book[h]["title"]) for p, a, h in sorted(rng.sample(x, N))])
g = defaultdict(list)
for r in chosen:
    if not r["match_author"].startswith("none:"):
        g[r["match_author"]].append(r)
save(out / "general.tsv", ["heading", "periods", "books", "example"],
     [(book[v[0]["match_htid"]]["author"], ", ".join(sorted({r["period"] for r in v})), len(v), book[v[0]["match_htid"]]["title"][:90])
      for k, v in sorted(g.items())])
