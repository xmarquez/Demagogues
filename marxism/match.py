"""Match Marxist authors, and books about Marxism, to general authors. See protocol.md.

Usage: py marxism/match.py POOL PRIVATE PUBLIC

Uses only catalogue details and page counts, never other words. For each author with k works, find the unused general
author whose k best works are closest, and pair the works one to one. Writes the chosen books to PRIVATE and the
balance tables to PUBLIC.
"""
import csv
import gzip
import os
import re
import sys
import unicodedata
from collections import Counter, defaultdict
from concurrent.futures import ProcessPoolExecutor
from pathlib import Path

import numpy as np
from scipy.optimize import linear_sum_assignment

SEED = 20261223
BIRTH = 25          # years between authors' births that count as one unit of cost
CAP = 10            # works per author and period
PLACE = 2           # cost of a different country of publication
TRIES = 40          # random draws for each period, keeping the best balanced
SHORTLIST = 60      # authors compared exactly after a quick screen
PERIODS = (("1890-1916", 1890, 1916), ("1917-1945", 1917, 1945), ("1946-1968", 1946, 1968), ("1969-1991", 1969, 1991))
BANDS = (2, 5, 20)  # democracy pages: 1, 2-4, 5-19, 20 or more


def person(author):
    """Surname, first given name and birth year without accents, or None for corporate, undated and missing authors."""
    m = re.match(r"([^,(]+), ([^\s,.(]+)[^(]*?(?:\([^0-9)]*\)[^(]*?)?,? ?(?:b\. |ca\. )?(1[5-9]\d\d)\??\s?-", author)
    return "|".join(plain(g) for g in m.groups()) if m else None


def plain(x):
    return re.sub(r"[^a-z0-9 -]", "", "".join(c for c in unicodedata.normalize("NFKD", x) if not unicodedata.combining(c)).lower())


def same(key):
    """Surname and birth year: anyone sharing both counts as one person when authors are used up."""
    return key if key.startswith("none:") else key.split("|")[0] + "|" + key.split("|")[-1]


def headings(name):
    with open(Path(__file__).with_name(name), encoding="utf8") as f:
        return [(r["author"], re.compile(r["heading"])) for r in csv.DictReader(f, delimiter="\t", quoting=csv.QUOTE_NONE)]


def main_title(title):
    """The title without its subtitle, authors, editors, notes or first article, so that one work catalogued twice counts once."""
    whole = re.sub(r"\s/.*$", "", title)
    short = re.split(r"[:;=]|,? \[?by\] |, by |(?<=[a-z)!?]{3})\. |,? \(?(?:[Ee]dited|[Tt]ranslated|[Tt]r\.) ", whole)[0]
    short = re.sub(r"\[.*?(\]|$)", " ", short)
    words = re.sub(r"[^a-z0-9 ]", " ", plain(short if re.search("[A-Za-z]", short) else whole))
    return re.sub(r"\s+", " ", re.sub(r"^\s*(the|an?) ", "", words)).strip()


# people and firms called Marx, and Eleanor Marx as a translator
NAMESAKES = re.compile(r"Morstein[- ]Marx|Alexander Marx|Olga Marx|Eleanor Marx[- ]Aveling|(Groucho|Harpo|Chico|Ann|Wesley) Marx"
                       r"|Marx Brothers|Karl Marx University|Marx [A-Z]\. ?[A-Z]|\(Mrs\. Marx")


def names_marx(title):
    """Whether the title itself, not the statement of authorship, has a word starting with Marx that isn't a namesake."""
    return bool(re.search(r"\bmarx(?!\s*,)", NAMESAKES.sub(" ", re.sub(r"\s/.*$", "", title)), re.I))


def place(code):
    return "US" if re.fullmatch(r"..u", code) else "UK" if re.fullmatch(r"..k", code) else "other"


def load(pool):
    known, barred = headings("authors.tsv"), headings("exclude.tsv")
    works, about, seen = defaultdict(list), set(), {}
    with gzip.open(pool, "rt", encoding="utf8", errors="replace") as f:
        for r in csv.DictReader(f, delimiter="\t", quoting=csv.QUOTE_NONE):
            author = re.sub(r"\s+", " ", unicodedata.normalize("NFC", r["author"])).strip()
            if author not in seen:
                seen[author] = (next((n for n, h in known if h.search(author)), None),
                                any(h.search(author) for _, h in barred), person(author),
                                next((int(y) for y in re.findall(r"\b(1[5-9]\d\d)\b", author)), np.nan))
            name, out, who, birth = seen[author]
            title = re.sub(r"\s/.*$", "", r["title"])
            if name:
                group, key = "by", name
            elif names_marx(title) and not author.startswith("Marx,"):
                group, key = "about", who or author or "none:" + r["bib"]
                about.add(who)
            else:
                group, key = "general", who or ("none:" + r["bib"] if not author else None)
            if key is None or (group == "general" and out):
                continue
            year = int(r["year"])
            period = next(p for p, a, b in PERIODS if a <= year <= b)
            works[period, group, key, main_title(r["title"])].append((r["htid"], r["bib"], year, place(r["place"]),
                int(r["usable"]), int(r["democracy"]), author, title[:100], birth))
    # nobody who wrote a book about Marxism can stand for general authors
    return {k: v for k, v in works.items() if not (k[1] == "general" and k[2] in about)}


def table(works, period, group, rng):
    """One random volume per work, as arrays sorted by author."""
    rows = [(key[2],) + v[rng.integers(len(v))] for key, v in sorted(works.items()) if key[:2] == (period, group)]
    rows = [r for r in rows if r[5] > 0]
    x = np.array([(r[3] // 10, {"US": 0, "UK": 1, "other": 2}[r[4]], np.log(r[5]), np.searchsorted(BANDS, r[6], "right"),
                   np.log(r[6]), r[9]) for r in rows], np.float32)
    return rows, x


def cost(a, b):
    """Rows of a against rows of b. One unit is a decade, 25% in length, half as many democracy pages again, or BIRTH years.

    Books or authors without a birth year cost nothing for it."""
    def gap(i, unit):
        return np.abs(a[:, None, i] - b[None, :, i]) / np.float32(unit)
    return (gap(0, 1) + PLACE * (a[:, None, 1] != b[None, :, 1]) + gap(2, np.log(1.25)) + gap(4, np.log(1.5))
            + np.nan_to_num(gap(5, BIRTH)))


def cap(rows, x, rng):
    by = defaultdict(list)
    for i, r in enumerate(rows):
        by[r[0]].append(i)
    return {k: sorted(rng.permutation(v)[:CAP]) for k, v in by.items()}


def pair(targets, rows, x, pool_rows, pool_x, used, sets, rng):
    """Largest authors first, each with as many general authors as there are sets, shared among the sets at random.

    Among close candidates, prefer one that offsets the set's running difference in length and democracy pages, so that
    small differences in the same direction don't add up. Returns target row, matched pool row and cost for each set. Matched authors are marked as used.
    """
    names = np.array([r[0] for r in pool_rows])
    starts = np.flatnonzero(np.r_[True, names[1:] != names[:-1]])
    sizes = np.diff(np.r_[starts, len(names)])
    heads = [str(h) for h in names[starts]]
    people = np.array([same(h) for h in heads])
    alone = np.array([h.startswith("none:") for h in heads])
    free = ~np.isin(people, sorted(used))
    out, short, drift = [[] for _ in range(sets)], [], np.zeros((sets, 2))
    unit = np.log([1.25, 1.5])
    order = sorted(rng.permutation(sorted(targets)), key=lambda k: -len(targets[k]))
    for key in order:
        mine = targets[key]
        c = cost(x[mine], pool_x)
        low = np.minimum.reduceat(c, starts, axis=1).sum(axis=0)
        found = []
        for k in rng.permutation(sets):
            ok = free & (sizes >= len(mine)) & (alone == key.startswith("none:"))
            bound = np.where(ok, low, np.inf)
            best = None
            for j in np.argsort(bound)[:SHORTLIST]:
                if not np.isfinite(bound[j]) or (best and bound[j] >= best[0]):
                    break
                block = c[:, starts[j]:starts[j] + sizes[j]]
                a, b = linear_sum_assignment(block)
                rows_j = starts[j] + b
                moved = drift[k] + ((pool_x[rows_j] - x[np.array(mine)[a]])[:, [2, 4]] / unit).sum(axis=0)
                total = block[a, b].sum() + np.abs(moved).sum()
                if best is None or total < best[0]:
                    best = (total, j, list(zip(np.array(mine)[a], rows_j, block[a, b])), moved)
            if best is None:
                break
            found.append((k, best))
            used.add(people[best[1]])
            free &= people != people[best[1]]
        if len(found) < sets:
            short.append((str(key), len(mine)))
            continue
        for k, best in found:
            out[k] += best[2]
            drift[k] = best[3]
    return out, short


def capped_pages(rows):
    """Democracy training pages with at most 50 a work, then at most 15% of the total from one author."""
    n = Counter()
    for r in rows:
        n[r[0]] += min(r[6], 50)
    share = max(n.values()) / sum(n.values())
    v = np.array(sorted(n.values()), float)
    for _ in range(200):
        v = np.minimum(v, .15 * v.sum())
    return sum(n.values()), share, int(v.sum()) if len(v) > 6 else 0


def imbalance(balance):
    """The worst difference between a matched set and its target. One is 10%, or 10 points of the share printed in a country.

    Ten is added if the protocol's rule is broken, so that a draw meeting it always comes first: median length and median
    democracy pages must differ by less than 10%.
    """
    worst, broken = 0, False
    for b in balance:
        t = next(o for o in balance if o[1] == o[2] == b[1])
        worst = max([worst] + [abs(b[i] / t[i] - 1) * 10 for i in (6, 7, 8)] + [abs(b[i] - t[i]) * 10 for i in (10, 11)])
        broken |= any(abs(b[i] / t[i] - 1) >= .1 for i in (6, 7))
    return worst + 10 * broken


def match_once(n, works, attempt):
    """Match one period with one random draw of works and volumes. The caller keeps the best balanced of TRIES draws."""
    period = PERIODS[n][0]
    chosen, balance, fit, failed = [], [], [], []
    rng = np.random.default_rng([SEED, n, attempt])
    g_rows, g_x = table(works, period, "general", rng)
    used, size = set(), None
    for group in ("by", "about"):
        rows, x = table(works, period, group, rng)
        targets = cap(rows, x, rng)
        if group == "by":
            size = sum(map(len, targets.values()))
        else:  # no more works than the group by Marxists, dropping whole authors at random
            keep, total = {}, 0
            for k in rng.permutation(sorted(targets)):
                if total + len(targets[k]) <= size:
                    keep[k] = targets[k]
                    total += len(targets[k])
            targets = keep
        sets = {group: [rows[i] for v in targets.values() for i in v]}
        labels = ("match", "placebo") if group == "by" else ("match",)
        paired, short = pair(targets, rows, x, g_rows, g_x, used, len(labels), rng)
        for label, got in zip(labels, paired):
            failed += [(period, group, label, k, s) for k, s in short]
            sets[label] = [g_rows[j] for _, j, _ in got]
            a, b = x[[i for i, _, _ in got]], g_x[[j for _, j, _ in got]]
            fit.append((period, group, label, len(got), np.mean(a[:, 0] == b[:, 0]), np.mean(np.abs(a[:, 0] - b[:, 0]) <= 1),
                        np.mean(a[:, 1] == b[:, 1]), np.mean(np.abs(a[:, 2] - b[:, 2]) <= np.log(1.25) + 1e-9),
                        np.mean(a[:, 3] == b[:, 3]), np.nanmedian(np.abs(a[:, 5] - b[:, 5]))))
            chosen += [(period, group, label, rows[i][0], rows[i][1], g_rows[j][0], g_rows[j][1], round(float(c), 3),
                        rows[i][8], g_rows[j][7], g_rows[j][8]) for i, j, c in got]
        for label, s in sets.items():
            pages, share, limited = capped_pages(s)
            balance.append((period, group, label, len(rows) if label == group else len(s), len(s), len({r[0] for r in s}), np.median([r[5] for r in s]),
                            np.median([r[6] for r in s]), np.mean([r[6] for r in s]),
                            sum(r[6] for r in s) / sum(r[5] for r in s), np.mean([r[4] == "US" for r in s]),
                            np.mean([r[4] == "UK" for r in s]), pages, share, limited))
    return chosen, balance, fit, failed


def main(pool, private, public):
    works = load(pool)
    Path(private).mkdir(parents=True, exist_ok=True)
    Path(public).mkdir(parents=True, exist_ok=True)
    parts = [{k: v for k, v in works.items() if k[0] == p[0]} for p in PERIODS]
    print("works in the pool:", {p[0]: len(x) for p, x in zip(PERIODS, parts)}, flush=True)
    del works
    done = []
    with ProcessPoolExecutor(max(2, min(10, os.cpu_count() - 4))) as ex:
        jobs = [[ex.submit(match_once, n, x, t) for t in range(TRIES)] for n, x in enumerate(parts)]
        for (period, _, _), job in zip(PERIODS, jobs):
            tries = [j.result() for j in job]
            scores = [imbalance(t[1]) for t in tries]
            done.append(tries[int(np.argmin(scores))])
            print(period, "worst imbalance of each draw:", [round(float(v), 2) for v in scores], flush=True)
    chosen, balance, fit, failed = ([r for d in done for r in d[i]] for i in range(4))

    def save(path, head, rows):
        with open(path, "w", newline="", encoding="utf8") as f:
            w = csv.writer(f, lineterminator="\n")
            w.writerow(head)
            w.writerows([[round(float(v), 4) if isinstance(v, (float, np.floating)) else v for v in r] for r in rows])

    save(Path(private, "matches.csv"), ["period", "group", "set", "author", "htid", "match_author", "match_htid", "cost",
                                        "title", "match_heading", "match_title"], chosen)
    save(Path(public, "balance.csv"), ["period", "group", "set", "available", "works", "authors", "median_pages", "median_democracy",
                                       "mean_democracy", "democracy_share", "us", "uk", "training_pages", "largest_author",
                                       "training_pages_limited"], balance)
    save(Path(public, "closeness.csv"), ["period", "group", "set", "works", "same_decade", "decade_within_1", "same_place",
                                         "length_within_25", "same_band",
                                         "median_birth_gap"], fit)
    print("authors without a match:", failed or "none")


if __name__ == "__main__":
    main(*sys.argv[1:])
