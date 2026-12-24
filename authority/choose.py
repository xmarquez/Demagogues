"""Choose and freeze the books for each word and decade, by the rules of v5/design.py. Run in the corpus container:

    choose.py lists     write lists/WORD-DECADE.tsv.gz: every volume whose pages contain the word, from the two scans
    choose.py draws     choose the decades with enough books, then freeze design/WORD-DECADE/ (never overwritten)

A list repeats HTRC's old search: any capitalisation, any part of speech, on an English page.
"""
import csv
import gzip
import os
import random
import sys
from collections import defaultdict
from pathlib import Path

CAPS = (10, 20, 40, 80, 150, 300, 500, 1000, 1500, 2000, 3000)
WORDS = ("authority", "authoritarian", "authoritarianism")
SEED = "authority-20261223-"
ENOUGH = 100  # training books per draw, counted from records with at least one page that meets the label rule
SCANS = ["../authority-20261222/scan/96/*.tsv", "../english-scan-20261222/scan/480/*.tsv"]


def sizes(n):
    """Test, calibration and training records per draw for n available records. Same rule as v5."""
    test, calibrate = min(200, max(1, n // 5)), min(120, max(1, n * 12 // 100))
    return test, calibrate, max([k for k in CAPS if k * 5 <= (n - test - calibrate) * 4] or [0])


def draw(item, groups, used):
    """Assign whole catalogue records to test, calibration and five training draws. `used` holds this word's earlier records."""
    keys = sorted(set(groups) - used)
    test, calibrate, cap = sizes(len(keys))
    rng = random.Random(SEED + item)
    rng.shuffle(keys)
    rows, members = {}, []
    for j, key in enumerate(keys[:test + calibrate]):
        rows[rng.choice(groups[key])] = (key, "test" if j < test else "calibrate")
    for i in range(1, 6):
        for j, key in enumerate(rng.sample(keys[test + calibrate:], cap), 1):
            htid = rng.choice(groups[key])
            rows[htid] = (key, "train")
            members.append((htid, key, i, j))
    ordered = sorted(rows)
    rng.shuffle(ordered)
    return test, calibrate, cap, len(keys), [(h,) + rows[h] for h in ordered], members


def save(path, fields, rows):
    with open(str(path) + ".part", "w") as f:
        w = csv.writer(f, delimiter="\t", lineterminator="\n")
        w.writerow(fields.split())
        w.writerows(rows)
    os.replace(str(path) + ".part", str(path))


def lists():
    import duckdb
    con = duckdb.connect()
    con.execute("SET threads=4")
    con.execute("SET memory_limit='8GB'")
    con.execute("CREATE VIEW s AS SELECT s.*, v.bib, v.order_decade AS decade FROM read_csv(%s, delim='\t', header=true, all_varchar=true, "
                "quote='') s JOIN read_parquet('../corpus-20261223/volumes.parquet') v USING (htid)" % SCANS)
    os.makedirs("lists", exist_ok=True)
    for word in WORDS:
        positive = "%s_noun::INT > 0" % word
        if word == "authoritarian":
            positive += " OR authoritarian_adjective::INT > 0"
        found = defaultdict(list)
        for decade, *row in con.execute("SELECT decade, htid, bib, {w}_match::INT, ({p})::INT FROM s WHERE {w}_match::INT > 0 ORDER BY htid".format(
                w=word, p=positive)).fetchall():
            found[decade].append(row)
        for decade, rows in sorted(found.items()):
            with gzip.open("lists/%s-%d.tsv.gz" % (word, decade), "wt") as f:
                for r in rows:
                    print(*r, sep="\t", file=f)
            print(word, decade, len(rows), flush=True)


def draws():
    coverage = []
    for word in WORDS:
        used, started = set(), False
        for path in sorted(Path("lists").glob(word + "-[0-9]*.tsv.gz")):
            item = path.name[:-7]
            year = int(item.split("-")[1])
            groups, usable, volumes = defaultdict(list), set(), 0
            with gzip.open(str(path), "rt") as f:
                for line in f:
                    htid, bib, _, positive = line.rstrip("\n").split("\t")
                    volumes += 1
                    groups[bib].append(htid)
                    if positive == "1":
                        usable.add(bib)
            fit = sizes(len(usable))[2] >= ENOUGH
            if started and not fit:
                raise SystemExit("A gap in the series at " + item)
            started = started or fit
            coverage.append([word, year, volumes, len(groups), len(usable), int(fit)])
            root = Path("design", item)
            if not fit:
                continue
            if (root / "draw.tsv").exists():
                with (root / "draw.tsv").open() as f:
                    used.update(r["bib"] for r in csv.DictReader(f, delimiter="\t"))
                continue
            root.mkdir(parents=True, exist_ok=True)
            test, calibrate, cap, n, rows, members = draw(item, groups, used)
            used.update(r[1] for r in rows)
            shards = 2 * ((len(rows) + 999) // 1000)
            save(root / "members.tsv", "period htid bib rep position", [(year,) + m for m in members])
            save(root / "plan.tsv", "term year raw eligible keys available cap calibrate test train shards",
                 [(word, year, volumes, volumes, len(groups), n, cap, calibrate, test, len(rows) - test - calibrate, shards)])
            save(root / "draw.tsv", "period htid bib role shard", [(year,) + r + (i % shards,) for i, r in enumerate(rows)])
            print(item, "volumes", volumes, "records", n, "with a usable page", len(usable), "training books", cap, "chosen", len(rows), flush=True)
    save("design/coverage.tsv", "word year volumes records usable_records fitted", coverage)


if __name__ == "__main__":
    {"lists": lists, "draws": draws}[sys.argv[1]]()
