"""Draw books from the corpus index and save the words on a few of their pages. See breadth/protocol.md.

Run on Rapoi from the breadth folder, inside corpus.sif:
    pages.py select            writes design/books.tsv
    pages.py extract settings  1860s settings books only
    pages.py extract main      every decade
Outputs hold volume IDs and page data, so they stay on scratch.
"""
import array
import bz2
import csv
import hashlib
import json
import multiprocessing
import os
import random
import re
import sys
from pathlib import Path

NOUNS = ("democracy", "liberty", "freedom")
FAMILY = re.compile(r"democra|(?:liberty|liberties|libertarian.*)$|(?:free|frees|freed|freer|freest|freeing|freedom.*)$")
KINDS = NOUNS + ("other",)
KEEP, LONG, DRAW, SETTINGS = 4, 120, 1150, 200
DECADES = range(1820, 2020, 10)


def describe(tokens, tags_of, noun):
    """Word counts and labels for one page. `tags_of` maps a grammar tag to bits, as in corpus/language.py."""
    words, mask, lower, numbers, capitals, letters = {}, 0, False, 0, 0, 0
    for token, tags in tokens.items():
        n = sum(k for k in tags.values() if k > 0)
        w = token.lower()
        if w in NOUNS:
            found = 0
            for tag, k in tags.items():
                if k > 0:
                    found |= tags_of.get(tag, 0)
            if found & noun:
                mask |= 1 << NOUNS.index(w)
                lower |= w == "democracy" and token == w
        if token[:1].isdigit():
            numbers += n
        elif token[:1].isalpha():
            letters += n
            capitals += n * token[0].isupper()
        if len(w) >= 3 and w.isascii() and w.isalpha() and not FAMILY.match(w):
            words[w] = words.get(w, 0) + n
    return dict(words=words, mask=mask, lower=lower, numbers=numbers / max(numbers + letters, 1), capitals=capitals / max(letters, 1))


def choose(book, seed, tags_of, noun, sample):
    """Up to KEEP random long pages of each kind. Returns (pages, counts of word pages before and after the length rule)."""
    pages, before, after = [], [0] * 4, [0] * 4
    for page in book["features"]["pages"]:
        tokens = (page.get("body") or {}).get("tokenPosCount")
        if page.get("calculatedLanguage") != "en" or int(page.get("sentenceCount") or 0) < 3 or not tokens:
            continue
        d = describe(tokens, tags_of, noun)
        kinds = [i for i in range(3) if d["mask"] >> i & 1] or [3]
        good = sum(d["words"].values()) >= LONG
        for i in kinds:
            before[i] += 1
            after[i] += good
        if good:
            pages.append(dict(d, seq=int(page["seq"]), kinds=kinds))
    rng, ranks = random.Random(seed), {}
    for i in ((0, 1, 2, 3) if sample == "shared" else (0, 3)):
        some = [j for j, p in enumerate(pages) if i in p["kinds"]]
        for r, j in enumerate(rng.sample(some, min(KEEP, len(some)))):
            ranks.setdefault(j, [0] * 4)[i] = r + 1
    return [dict(pages[j], rank=ranks[j]) for j in sorted(ranks)], before, after


def read(job):
    import files
    from language import LANGUAGE, NOUN
    row, sample = job
    path = next(p for p in (files.CACHE / files.stub(row["htid"], old) for old in (False, True)) if p.is_file())
    book = json.loads(bz2.decompress(path.read_bytes()).decode("utf-8"))
    return row, choose(book, "breadth-" + row["htid"], LANGUAGE.tags, NOUN, sample)


def select():
    import duckdb
    import pyarrow as pa
    import search
    con = duckdb.connect()
    con.execute("SET threads=8; SET memory_limit='16GB'")
    used = set()
    for y in (1830, 1860, 1900, 1940, 1970, 2000):
        with open("pilot/design/%d/draw.tsv" % y) as f:
            used |= {r["bib"] for r in csv.DictReader(f, delimiter="\t")}
    assert len(used) == 79429
    con.register("used", pa.table({"bib": pa.array(sorted(used))}))
    clean = "trim(regexp_replace(regexp_replace(lower(%s), '[^a-z0-9 ]', '', 'g'), '\\s+', ' ', 'g'))"
    name = clean % "regexp_extract(author, '^[^,]+(,\\s*[^\\s,.]+)?')"
    title = clean % "split_part(split_part(split_part(title, ' /', 1), ':', 1), ';', 1)"
    con.execute("CREATE TEMP TABLE b AS SELECT vol, htid, bib, place, best_year, best_year // 10 * 10 AS decade, "
                "CASE WHEN coalesce(author, '') = '' THEN 'record ' || bib ELSE %s || '|' || %s END AS work FROM %s "
                "WHERE status = 'read' AND part = 'main' AND serial_type = 'book' AND date_confidence IN ('medium', 'high') "
                "AND best_year BETWEEN 1700 AND 2019" % (name, title, search.dated()))
    con.execute("CREATE TEMP TABLE w AS SELECT work, min(decade) AS first FROM b GROUP BY 1")
    for noun in NOUNS:
        con.execute("CREATE TEMP TABLE %s AS SELECT vol FROM %s WHERE noun_pages > 0" % (noun, search.postings(noun)))
    parts = []
    for sample, nouns in (("democracy", NOUNS[:1]), ("shared", NOUNS)):
        inside = " AND ".join("vol IN (SELECT vol FROM %s)" % n for n in nouns)
        parts.append("SELECT '%s' AS sample, decade, row_number() OVER (PARTITION BY decade ORDER BY md5('%s-order-' || work)) AS place_in_order, "
                     "htid, bib, best_year AS year, place, first = decade AS first FROM (SELECT * FROM b WHERE decade >= 1820 AND %s "
                     "AND bib NOT IN (SELECT bib FROM used) QUALIFY row_number() OVER (PARTITION BY decade, work ORDER BY md5('breadth-' || htid)) = 1) "
                     "JOIN w USING (work)" % (sample, sample, inside))
    con.execute("CREATE TEMP TABLE chosen AS SELECT * FROM (%s) WHERE place_in_order <= %d" % (" UNION ALL ".join(parts), DRAW + SETTINGS))
    rows = con.execute("SELECT * FROM chosen ORDER BY sample, decade, place_in_order")
    head = [d[0] for d in rows.description]
    with open("design/books.tsv.part", "w") as f:
        out = csv.writer(f, delimiter="\t", lineterminator="\n")
        out.writerow(head)
        out.writerows(rows.fetchall())
    os.replace("design/books.tsv.part", "design/books.tsv")
    for r in con.execute("SELECT sample, decade, count(*), count(DISTINCT bib) FROM chosen GROUP BY ALL ORDER BY 1, 2").fetchall():
        print(*r)


def extract(which):
    with open("design/books.tsv") as f:
        books = list(csv.DictReader(f, delimiter="\t"))
    with multiprocessing.Pool(int(os.environ["SLURM_CPUS_PER_TASK"])) as pool:
        for sample in ("democracy", "shared"):
            for decade in ([1860] if which == "settings" else DECADES):
                base = "pages/%s-%s-%d" % (which, sample, decade)
                if Path(base + ".ok").exists():
                    continue
                # Settings books come from the 1860s only. Everywhere else the order starts at 1.
                skip = SETTINGS if decade == 1860 else 0
                span = range(1, SETTINGS + 1) if which == "settings" else range(skip + 1, skip + DRAW + 1)
                jobs = [(b, sample) for b in books if b["sample"] == sample and int(b["decade"]) == decade and int(b["place_in_order"]) in span]
                ids, total = {}, 0
                with open(base + ".bin", "wb") as data, open(base + ".tsv", "w") as rows, open(base + ".books", "w") as log:
                    print("book", "seq", "lower", "numbers", "capitals", *KINDS, "size", sep="\t", file=rows)
                    print("book", "bib", "year", "place", "first", *("before_" + k for k in KINDS), *("after_" + k for k in KINDS), sep="\t", file=log)
                    for b, (pages, before, after) in pool.imap(read, jobs, chunksize=4):
                        print(b["place_in_order"], b["bib"], b["year"], b["place"], b["first"], *before, *after, sep="\t", file=log)
                        for p in pages:
                            pairs = array.array("i")
                            for w, n in p["words"].items():
                                pairs.extend((ids.setdefault(w, len(ids) + 1), n))
                            data.write(pairs.tobytes())
                            total += len(pairs) // 2
                            print(b["place_in_order"], p["seq"], int(p["lower"]), "%.4f" % p["numbers"], "%.4f" % p["capitals"], *p["rank"],
                                  len(pairs) // 2, sep="\t", file=rows)
                with open(base + ".words", "w") as f:
                    f.write("\n".join(ids) + "\n")
                assert os.path.getsize(base + ".bin") == 8 * total
                Path(base + ".ok").touch()
                print(base, len(jobs), "books", total, "entries", len(ids), "words", flush=True)


if __name__ == "__main__":
    select() if sys.argv[1] == "select" else extract(sys.argv[2])
