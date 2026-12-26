"""Check the matched books against the catalogue pool, without using match.py. Usage: py marxism/check.py POOL PRIVATE"""
import csv
import gzip
import re
import sys
import unicodedata
from collections import Counter, defaultdict
from pathlib import Path


def rows(f):
    return csv.DictReader(f, delimiter="\t", quoting=csv.QUOTE_NONE)


here = Path(__file__).parent
lists = {n: [re.compile(r["heading"]) for r in rows(open(here / n, encoding="utf8"))] for n in ("authors.tsv", "exclude.tsv")}
chosen = list(csv.DictReader(open(Path(sys.argv[2], "matches.csv"), encoding="utf8")))
ids = {r[k] for r in chosen for k in ("htid", "match_htid")}
with gzip.open(sys.argv[1], "rt", encoding="utf8", errors="replace") as f:
    book = {r["htid"]: r for r in rows(f) if r["htid"] in ids}
assert set(book) == ids, "a chosen book is not in the pool"


def heading(h):
    return re.sub(r"\s+", " ", unicodedata.normalize("NFC", book[h]["author"])).strip()


def listed(h, name):
    return any(p.search(heading(h)) for p in lists[name])


def marx(h):
    title = re.sub(r"\s/.*$", "", book[h]["title"])
    for name in ("Morstein Marx", "Alexander Marx", "Olga Marx", "Eleanor Marx Aveling", "Marx Brothers", "Groucho Marx"):
        title = title.replace(name, "")
    return bool(re.search(r"\bmarx(?!\s*,)", title, re.I))


def opening(h):
    """The title up to its first punctuation, without a leading article."""
    return re.sub(r"^(the|an?) ", "", re.split(r"[^\w' ]", book[h]["title"].lower())[0].strip())


periods = {"1890-1916": (1890, 1916), "1917-1945": (1917, 1945), "1946-1968": (1946, 1968), "1969-1991": (1969, 1991)}
target, general, works, people = defaultdict(set), Counter(), Counter(), defaultdict(set)
for r in chosen:
    a, b, p = r["htid"], r["match_htid"], r["period"]
    for h in (a, b):
        assert periods[p][0] <= int(book[h]["year"]) <= periods[p][1] and int(book[h]["democracy"]) > 0
    assert listed(a, "authors.tsv") if r["group"] == "by" else marx(a) and not listed(a, "authors.tsv")
    assert not re.search(r"\bmarx(ism|ist|ian)", re.sub(r"\s/.*$", "", book[b]["title"]), re.I) and not listed(b, "authors.tsv") and not listed(b, "exclude.tsv")
    target[p, r["group"], r["set"]].add(a)
    general[p, book[b]["bib"]] += 1
    works[p, r["group"], r["set"], r["author"]] += 1
    if not r["match_author"].startswith("none:"):
        k = r["match_author"].split("|")
        people[p, k[0], k[-1]].add((r["group"], r["set"], r["author"]))
assert max(general.values()) == 1, "a general catalogue record is used twice in a period"
assert max(works.values()) <= 10, "an author has more than ten works"
assert all(len(v) == 1 for v in people.values()), "a general author is matched twice"
assert all(target[p, "by", "match"] == target[p, "by", "placebo"] for p in periods), "the two general sets differ in targets"
twice = Counter((r["period"], r["author"], opening(r["htid"])) for r in chosen if r["group"] == "by" and r["set"] == "match")
print("look at, same author, period and opening words:", [k for k, n in twice.items() if n > 1] or "none")
print("passed:", len(chosen), "pairs of books,", len(ids), "volumes")
