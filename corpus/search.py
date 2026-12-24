"""Search the finished index. Reads one request as JSON on standard input and writes a compressed CSV to standard output.

Runs in the container, from the run folder on scratch. corpus/search.R sends the requests, and corpus/README.md explains them.

    {"ask": "books",   "words": ["despotism"], ...}            one row for each volume with the word
    {"ask": "history", "words": ["despotism", "autocracy"]}    counts and totals for each word and year
    {"ask": "pages",   "words": ["authority", "liberty"]}      pages with every word, from the original files

Filters, all optional: from, to, serials (exclude, include, only), part (main, all), min_date_confidence (low, medium, high),
within (volume IDs, or the name of a list in lists/; an empty list matches nothing), limit, order (year, random or records). History also takes
every, the years to group.
long_s (true or false) also counts misread spellings, such as defpotifm, in volumes from before 1820.
"""
import bisect
import bz2
import csv
import gzip
import io
import itertools
import json
import multiprocessing
import os
import sys
from pathlib import Path

import duckdb

import files

RUN = os.environ.get("INDEX", "full")
# Volumes whose label gave a year that nothing in the text supports. See "How good are the dates?" in corpus/README.md
FIXES = Path(__file__).resolve().with_name("date_fixes.csv")
CONFIDENCE = ["low", "medium", "high"]
COUNTS = ["match_pages", "usable_pages", "noun_pages", "adjective_pages", "verb_pages", "noun_or_adjective_pages", "lower_noun_pages",
          "occurrences"]
# Many pages mention years well after the catalogue date: see "Dates" in notes/CORPUS_INDEX_PLAN.md
LATE_TEXT = "(v.late_year_pages >= 3 AND v.late_year_pages >= 0.2 * v.year_pages)"

# Measured on 24 December 2026 for 24 misreadings and 30 pairs of real words. Before 1800 the long s was usually read as the old letter or as f.
# Misread spellings are 3 to 7% of uses in the 1810s and under 1% in the 1820s. In modern books they are almost gone: at most 0.25 uses per
# million words, and 0.3% of the right spelling. The rarest real words were fong (0.57 per million) and rife (1.1, or 1.5% of rise).
LONG_S_BEFORE = 1820
MODERN = "status = 'read' AND part = 'main' AND serial_type = 'book' AND best_year BETWEEN 1900 AND 2009"
REAL_RATE, RARE_RATE, REAL_SHARE = 0.4, 0.05, 0.01
MOST_S = 6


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


def long_s_forms(word):
    """Every way the long s could have been read: each s except the last letter as s, the old letter or f."""
    places = [i for i, c in enumerate(word[:-1]) if c == "s"]
    if len(places) > MOST_S:
        raise SystemExit("%s has too many spellings to search with long_s" % word)
    forms = []
    for letters in itertools.product("s\u017ff", repeat=len(places)):
        form = list(word)
        for i, letter in zip(places, letters):
            form[i] = letter
        forms.append("".join(form))
    return forms[1:]  # the first is the word itself


def postings_of(forms):
    """Rows for several spellings, reading each file once."""
    files_, cuts = {}, [c.encode() for c in json.loads(Path(RUN, "cuts.json").read_text())]
    for form in forms:
        files_.setdefault(bisect.bisect_right(cuts, form.encode()), []).append(form)
    return "(%s)" % " UNION ALL ".join("SELECT * FROM read_parquet('%s/postings/%03d.parquet') WHERE word IN (%s)" % (
        RUN, k, ", ".join(map(quoted, some))) for k, some in sorted(files_.items()))


def other_words(word, form):
    """The words that a misread form could be instead: those with some of its f's right and every other changed letter an s."""
    places = [i for i, c in enumerate(form) if c == "f" and word[i] == "s"]
    return {"".join("f" if i in some else c for i, c in enumerate(word))
            for n in range(1, len(places) + 1) for some in itertools.combinations(places, n)}


def misreadings(con, word, asked):
    """(spellings to add, real words that rule out others). Real words are still common in modern books, or are being searched for too.

    For sorest, forest is a real word, so foreft and fore\u017ft are left out as well: they are misread forests.
    """
    forms = long_s_forms(word)
    if not forms:
        return [], []
    rate = dict(con.execute("SELECT word, 1e6 * sum(occurrences) / (SELECT sum(words) FROM volumes WHERE %s) FROM %s JOIN volumes USING (vol) "
                            "WHERE %s GROUP BY word" % (MODERN, postings_of([word] + forms), MODERN)).fetchall())
    right = float(rate.get(word, 0))
    real = {f for f in forms if "\u017f" not in f and (
        f in asked or rate.get(f, 0) > REAL_RATE or rate.get(f, 0) > RARE_RATE and rate[f] > REAL_SHARE * right)}
    return [f for f in forms if not other_words(word, f) & real], sorted(real)


def report(word, found, real):
    """Say which spellings were added, so that a strange one can be noticed."""
    note = "no misread spellings found"
    if found:
        note = "misread spellings added before %d: " % LONG_S_BEFORE + ", ".join("%s (%s)" % (f, format(n, ",")) for f, n in found[:4])
        if len(found) > 4:
            note += " and %d more (%s)" % (len(found) - 4, format(sum(n for _, n in found[4:]), ","))
    print(word + ": " + note + ("; left out as real words: " + ", ".join(real) if real else ""), file=sys.stderr)


def dated():
    """The table of volumes, with the catalogue's year and low confidence for those in date_fixes.csv. The index files keep the label's year."""
    return ("(SELECT i.* REPLACE (CASE WHEN f.htid IS NULL THEN i.best_year ELSE i.rights_year END AS best_year, "
            "CASE WHEN f.htid IS NULL THEN i.date_confidence ELSE 'low' END AS date_confidence, "
            "CASE WHEN f.htid IS NULL THEN i.date_flag ELSE 'label year not supported by the text' END AS date_flag) "
            "FROM read_parquet('%s/volumes.parquet') i LEFT JOIN (SELECT htid, label_year::INTEGER AS label_year FROM read_csv(%s, header=true, "
            "all_varchar=true)) f ON f.htid = i.htid AND f.label_year = i.best_year)" % (RUN, quoted(FIXES)))


def uses(con, request, words):
    """For each word, a table of counts by volume. With long_s, misread spellings in old volumes are added to the word's own counts."""
    if not request.get("long_s"):
        return {w: postings(w) for w in words}, {}
    con.execute("CREATE TEMP VIEW volumes AS SELECT * FROM %s" % dated())
    tables, added = {}, {}
    for i, word in enumerate(words):
        forms, real = misreadings(con, word, words)
        # Two spellings can share a page, so added page counts are a little high. They can't exceed the pages there are.
        limits = {c: "any_value(v.%s)" % ("english_pages" if c == "match_pages" else "usable_pages") for c in COUNTS if c != "occurrences"}
        con.execute("CREATE TEMP TABLE r%d AS SELECT p.*, v.best_year FROM %s p JOIN v USING (vol) WHERE p.word = %s OR v.best_year < %d" % (
            i, postings_of([word] + forms), quoted(word), LONG_S_BEFORE))
        con.execute("CREATE TEMP TABLE u%d AS SELECT vol, %s FROM r%d p JOIN v USING (vol) GROUP BY vol" % (i, ", ".join(
            ("least(sum(p.%s), %s)" % (c, limits[c]) if c in limits else "sum(p.%s)" % c) + "::BIGINT AS " + c for c in COUNTS), i))
        found = con.execute("SELECT word, sum(occurrences)::BIGINT FROM r%d WHERE word <> %s GROUP BY 1 ORDER BY 2 DESC, 1" % (
            i, quoted(word))).fetchall()
        report(word, found, real)
        tables[word], added[word] = "u%d" % i, forms
    return tables, added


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
    if within is not None:  # an empty list means no volumes, not every volume
        within = [within] if isinstance(within, str) else within
        if len(within) == 1 and "." not in within[0]:  # every volume ID has a full stop
            if not within[0].replace("-", "").isalnum() or not Path("lists", within[0] + ".txt").is_file():
                raise SystemExit("No saved list called " + within[0])
            within = Path("lists", within[0] + ".txt").read_text().split("\n")
        import pyarrow as pa
        con.register("ids", pa.table({"htid": pa.array(sorted({i for i in within if i}), pa.string())}))
        where.append("htid IN (SELECT htid FROM ids)")
    con.execute("CREATE TEMP TABLE v AS SELECT * FROM %s WHERE %s" % (dated(), " AND ".join(where)))


DETAILS = ("v.htid, v.best_year AS year, v.date_confidence, concat_ws('; ', nullif(v.date_flag, ''), CASE WHEN %s THEN "
           "'text mentions later years' END) AS date_warning, v.rights_year, v.title, v.author, v.imprint, v.label, v.serial_type, v.part, "
           "v.bib AS record, v.usable_pages AS volume_usable_pages, v.words AS volume_words" % LATE_TEXT)


def order(request):
    """Sorting and limit. "random" draws volumes, so a long set gets no more than its share. "records" draws whole catalogue records."""
    how, limit = request.get("order", "year"), request.get("limit")
    limit = None if limit is None else int(limit)
    if limit is not None and limit < 0:
        raise SystemExit("limit can't be negative")
    if how == "records":
        first = "" if limit is None else " QUALIFY dense_rank() OVER (ORDER BY v.random_key, v.bib) <= %d" % limit
        return first + " ORDER BY v.random_key, v.bib, v.vol"
    keys = {"year": "v.best_year, v.random_key, v.vol", "random": "md5('corpus-20261223' || v.htid), v.vol"}
    if how not in keys:
        raise SystemExit("order must be year, random or records")
    return " ORDER BY " + keys[how] + ("" if limit is None else " LIMIT %d" % limit)


def books(con, request):
    words = words_of(request)
    counts, _ = uses(con, request, words)
    columns, joins = [], ""
    for i, word in enumerate(words):
        columns += ["p%d.%s AS %s" % (i, c, c if len(words) == 1 else '"%s_%s"' % (word.replace('"', '""'), c)) for c in COUNTS]
        joins += " JOIN %s p%d ON p%d.vol = v.vol" % (counts[word], i, i)
    return con.execute("SELECT %s, %s FROM v%s%s" % (DETAILS, ", ".join(columns), joins, order(request)))


def history(con, request):
    """Totals come from the same volumes as the counts, so that shares are right. Years without the word are kept, as zeros."""
    every = int(request.get("every", 1))
    if every < 1:
        raise SystemExit("every must be at least 1")
    con.execute("CREATE TEMP TABLE t AS SELECT %d * (best_year // %d) AS year, count(*) AS all_volumes, count(DISTINCT bib) AS all_records, "
                "sum(english_pages) AS all_english_pages, sum(usable_pages) AS all_usable_pages, sum(words) AS all_words FROM v GROUP BY 1" % (every, every))
    parts, words = [], words_of(request)
    tables, _ = uses(con, request, words)
    for i, word in enumerate(words):
        con.execute("CREATE TEMP TABLE h%d AS SELECT %d * (v.best_year // %d) AS year, count(*) AS volumes, count(DISTINCT v.bib) AS records, "
                    "%s FROM %s p JOIN v USING (vol) GROUP BY 1" % (i, every, every, ", ".join("sum(p.%s) AS %s" % (c, c) for c in COUNTS), tables[word]))
        counts = ", ".join("coalesce(h.%s, 0)::BIGINT AS %s" % (c, c) for c in ["volumes", "records"] + COUNTS)
        parts.append("SELECT %d AS place, %s AS word, t.year, %s, t.* EXCLUDE (year) FROM t LEFT JOIN h%d h USING (year)" % (
            i, quoted(word), counts, i))
    return con.execute("SELECT * EXCLUDE (place) FROM (%s) ORDER BY place, year" % " UNION ALL ".join(parts))


def open_volume(job):
    """Pages of one volume with every word: page number, whether it has three sentences, and each word's count."""
    htid, words, spelling = job  # spelling: the word that each token counts towards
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
            word = spelling.get(token.lower())
            if word:
                counts[word] += sum(tags.values())
        if all(counts.values()):
            found.append([int(page["seq"]), (page["sentenceCount"] or 0) >= 3] + list(counts.values()))
    return htid, found


def pages(con, request):
    words = words_of(request)
    tables, added = uses(con, request, words)
    joins = "".join(" JOIN %s p%d ON p%d.vol = v.vol" % (tables[w], i, i) for i, w in enumerate(words))
    plain = {w: w for w in words}
    old = dict(plain, **{f: w for w in words for f in added.get(w, [])})
    held = con.execute("SELECT count(*) FROM v%s" % joins).fetchone()[0]
    rows = con.execute("SELECT v.htid, v.best_year, v.date_confidence, v.title FROM v%s%s" % (joins, order(request))).fetchall()
    about, missing = {r[0]: r[1:] for r in rows}, 0
    result = []
    with multiprocessing.get_context("spawn").Pool(int(os.environ.get("SLURM_CPUS_PER_TASK", "2"))) as pool:
        for htid, found in pool.imap_unordered(open_volume, [
                (h, words, old if a[0] < LONG_S_BEFORE else plain) for h, a in about.items()], chunksize=8):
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
    unknown = set(request) - {"ask", "words", "from", "to", "serials", "part", "min_date_confidence", "within", "limit", "order", "every", "long_s"}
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
