"""Search the finished index. Reads one request as JSON on standard input and writes a compressed CSV to standard output.

Runs in the container, from the run folder on scratch. corpus/search.R sends the requests, and corpus/README.md explains them.

    {"ask": "books",   "words": ["despotism"], ...}            one row for each volume with the word
    {"ask": "history", "words": ["despotism", "autocracy"]}    counts and totals for each word and year
    {"ask": "pages",   "words": ["authority", "liberty"]}      pages with every word, from the original files

Filters, all optional: from, to, serials (exclude, include, only), part (main, all), min_date_confidence (low, medium, high),
within (volume IDs, or the name of a list in lists/), limit, order (year or random). History also takes every, the years to group.
"""
import bisect
import bz2
import csv
import gzip
import io
import json
import multiprocessing
import os
import sys
from pathlib import Path

import duckdb

import files

RUN = os.environ.get("INDEX", "full")
CONFIDENCE = ["low", "medium", "high"]
COUNTS = ["match_pages", "usable_pages", "noun_pages", "adjective_pages", "verb_pages", "noun_or_adjective_pages", "lower_noun_pages",
          "occurrences"]
# Many pages mention years well after the catalogue date: see "Dates" in notes/CORPUS_INDEX_PLAN.md
LATE_TEXT = "(v.late_year_pages >= 3 AND v.late_year_pages >= 0.2 * v.year_pages)"


def quoted(text):
    return "'" + str(text).replace("'", "''") + "'"


def words_of(request):
    words = [w.lower() for w in request["words"]]
    if not words or len(set(words)) != len(words) or any(not w or w.split() != [w] for w in words):
        raise SystemExit("Give one or more different single words. The index has no phrases.")
    return words


def postings(word):
    """The one file that can hold this word. The files divide the alphabet at the words in cuts.json."""
    cuts = json.loads(Path(RUN, "cuts.json").read_text())
    k = bisect.bisect_right([c.encode() for c in cuts], word.encode())
    return "(SELECT * FROM read_parquet('%s/postings/%03d.parquet') WHERE word = %s)" % (RUN, k, quoted(word))


def chosen(con, request):
    """Make table v: the volumes that pass the filters."""
    where = ["status = 'read'"]
    if request.get("from") is not None:
        where.append("best_year >= %d" % int(request["from"]))
    if request.get("to") is not None:
        where.append("best_year <= %d" % int(request["to"]))
    where.append({"exclude": "serial_type = 'book'", "include": "true", "only": "serial_type <> 'book'"}[request.get("serials", "exclude")])
    where.append({"main": "part = 'main'", "all": "true"}[request.get("part", "main")])
    good = CONFIDENCE[CONFIDENCE.index(request.get("min_date_confidence", "low")):]
    where.append("date_confidence IN (%s)" % ", ".join(map(quoted, good)))
    within = request.get("within")
    if within:
        within = [within] if isinstance(within, str) else within
        if len(within) == 1 and "." not in within[0]:  # every volume ID has a full stop
            if not within[0].replace("-", "").isalnum() or not Path("lists", within[0] + ".txt").is_file():
                raise SystemExit("No saved list called " + within[0])
            within = Path("lists", within[0] + ".txt").read_text().split("\n")
        import pyarrow as pa
        con.register("ids", pa.table({"htid": pa.array(sorted({i for i in within if i}), pa.string())}))
        where.append("htid IN (SELECT htid FROM ids)")
    con.execute("CREATE TEMP TABLE v AS SELECT * FROM read_parquet('%s/volumes.parquet') WHERE %s" % (RUN, " AND ".join(where)))


DETAILS = ("v.htid, v.best_year AS year, v.date_confidence, concat_ws('; ', nullif(v.date_flag, ''), CASE WHEN %s THEN "
           "'text mentions later years' END) AS date_warning, v.rights_year, v.title, v.author, v.imprint, v.label, v.serial_type, v.part, "
           "v.bib AS record, v.usable_pages AS volume_usable_pages, v.words AS volume_words" % LATE_TEXT)


def order(request):
    first = {"year": "v.best_year, v.random_key, v.vol", "random": "v.random_key, v.vol"}[request.get("order", "year")]
    return " ORDER BY " + first + (" LIMIT %d" % int(request["limit"]) if request.get("limit") else "")


def books(con, request):
    words = words_of(request)
    columns, joins = [], ""
    for i, word in enumerate(words):
        columns += ["p%d.%s AS %s" % (i, c, c if len(words) == 1 else '"%s_%s"' % (word.replace('"', '""'), c)) for c in COUNTS]
        joins += " JOIN %s p%d ON p%d.vol = v.vol" % (postings(word), i, i)
    return con.execute("SELECT %s, %s FROM v%s%s" % (DETAILS, ", ".join(columns), joins, order(request)))


def history(con, request):
    """Totals come from the same volumes as the counts, so that shares are right. Years without the word are kept, as zeros."""
    every = int(request.get("every", 1))
    if every < 1:
        raise SystemExit("every must be at least 1")
    con.execute("CREATE TEMP TABLE t AS SELECT %d * (best_year // %d) AS year, count(*) AS all_volumes, count(DISTINCT bib) AS all_records, "
                "sum(english_pages) AS all_english_pages, sum(usable_pages) AS all_usable_pages, sum(words) AS all_words FROM v GROUP BY 1" % (every, every))
    parts = []
    for i, word in enumerate(words_of(request)):
        con.execute("CREATE TEMP TABLE h%d AS SELECT %d * (v.best_year // %d) AS year, count(*) AS volumes, count(DISTINCT v.bib) AS records, "
                    "%s FROM %s p JOIN v USING (vol) GROUP BY 1" % (i, every, every, ", ".join("sum(p.%s) AS %s" % (c, c) for c in COUNTS), postings(word)))
        counts = ", ".join("coalesce(h.%s, 0)::BIGINT AS %s" % (c, c) for c in ["volumes", "records"] + COUNTS)
        parts.append("SELECT %d AS place, %s AS word, t.year, %s, t.* EXCLUDE (year) FROM t LEFT JOIN h%d h USING (year)" % (
            i, quoted(word), counts, i))
    return con.execute("SELECT * EXCLUDE (place) FROM (%s) ORDER BY place, year" % " UNION ALL ".join(parts))


def open_volume(job):
    """Pages of one volume with every word: page number, whether it has three sentences, and each word's count."""
    htid, words = job
    path = next((p for p in (files.CACHE / files.stub(htid, old) for old in (False, True)) if p.is_file()), None)
    if path is None:
        return htid, None
    found = []
    for page in json.loads(bz2.decompress(path.read_bytes()).decode("utf-8"))["features"]["pages"]:
        tokens = (page.get("body") or {}).get("tokenPosCount")
        if page["calculatedLanguage"] != "en" or not tokens:
            continue
        counts = dict.fromkeys(words, 0)
        for token, tags in tokens.items():
            if token.lower() in counts:
                counts[token.lower()] += sum(tags.values())
        if all(counts.values()):
            found.append([int(page["seq"]), (page["sentenceCount"] or 0) >= 3] + list(counts.values()))
    return htid, found


def pages(con, request):
    words = words_of(request)
    joins = "".join(" JOIN %s p%d ON p%d.vol = v.vol" % (postings(w), i, i) for i, w in enumerate(words))
    held = con.execute("SELECT count(*) FROM v%s" % joins).fetchone()[0]
    rows = con.execute("SELECT v.htid, v.best_year, v.date_confidence, v.title FROM v%s%s" % (joins, order(request))).fetchall()
    about, missing = {r[0]: r[1:] for r in rows}, 0
    result = []
    with multiprocessing.get_context("spawn").Pool(int(os.environ.get("SLURM_CPUS_PER_TASK", "2"))) as pool:
        for htid, found in pool.imap_unordered(open_volume, [(h, words) for h in about], chunksize=8):
            if found is None:
                missing += 1
                continue
            result += [[htid, *about[htid], *page] for page in found]
    if missing:
        raise SystemExit("%d files could not be found" % missing)
    print("volumes with every word: %d; opened: %d; with every word on one page: %d" % (held, len(rows), len({r[0] for r in result})),
          file=sys.stderr)
    return ["htid", "year", "date_confidence", "title", "seq", "usable"] + words, sorted(result, key=lambda r: (r[1], r[0], r[4]))


def main():
    request = json.load(sys.stdin)
    unknown = set(request) - {"ask", "words", "from", "to", "serials", "part", "min_date_confidence", "within", "limit", "order", "every"}
    if unknown:
        raise SystemExit("Unknown settings: " + ", ".join(sorted(unknown)))
    con = duckdb.connect()
    con.execute("SET threads=%d" % int(os.environ.get("SLURM_CPUS_PER_TASK", "2")))
    con.execute("SET memory_limit='%s'" % os.environ.get("DUCKDB_MEMORY", "5GB"))
    chosen(con, request)
    answer = {"books": books, "history": history, "pages": pages}[request["ask"]](con, request)
    with gzip.GzipFile(fileobj=sys.stdout.buffer, mode="wb", compresslevel=3) as packed, \
            io.TextIOWrapper(packed, encoding="utf-8", newline="") as out:
        table = csv.writer(out, lineterminator="\n")
        if isinstance(answer, tuple):
            table.writerow(answer[0])
            table.writerows(answer[1])
        else:
            table.writerow([d[0] for d in answer.description])
            while rows := answer.fetchmany(50000):
                table.writerows(rows)


if __name__ == "__main__":
    main()
