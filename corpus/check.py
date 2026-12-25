"""Check a finished index against two separately written counts. Usage: check.py RUN [VOLUMES|all [STRETCHES]].

1. The authority scans (authority/scan.py), for the eight words they counted, in every main volume. English only.
2. A plain, slow recount of every word in some random volumes, from the original files. In a large index only words in a few random
   stretches are compared, because finding one volume's words means reading a whole stretch.

It also looks for repeated pairs of word and volume. The rules for each language are written out again here, not shared with count.py.
"""
import bisect
import bz2
import json
import multiprocessing
import os
import random
import sys
import unicodedata
from pathlib import Path

import duckdb

import files

WORDS = "authority authorities authoritarian authoritarians authoritarianism democracy liberty freedom".split()
SCANS = ["../authority-20261222/scan/96/*.tsv", "../english-scan-20261222/scan/480/*.tsv"]
CODE = os.environ.get("CORPUS_LANGUAGE", "en")
NOUN, ADJECTIVE, VERB = {
    "en": ({"NN", "NNP", "NNS"}, {"JJ", "JJR", "JJS"}, {"VB", "VBD", "VBG", "VBN", "VBP", "VBZ"}),
    "fr": ({"N", "NC", "NPP"}, {"ADJ"}, {"V", "VIMP", "VINF", "VPP", "VPR", "VS"}),
    "de": ({"NN", "NE"}, {"ADJA", "ADJD"}, {"VVFIN", "VVINF", "VVPP", "VVIZU", "VVIMP", "VAFIN", "VAINF", "VAPP", "VAIMP", "VMFIN", "VMINF",
                                            "VMPP"}),
}[CODE]


def spelled(token):
    word = token.lower()
    if CODE == "en":
        return word
    plain = word
    for c in "\u017f\ufb00\ufb01\ufb02\ufb03\ufb04\ufb05\ufb06":
        plain = plain.replace(c, unicodedata.normalize("NFKC", c))
    return plain.replace("\u00ad", "") or word


def recount(job):
    vol, htid = job
    path = next(p for p in (files.CACHE / files.stub(htid, old) for old in (False, True)) if p.is_file())
    result = {}
    for page in json.loads(bz2.decompress(path.read_bytes()).decode("utf-8"))["features"]["pages"]:
        tokens = (page.get("body") or {}).get("tokenPosCount")
        if page["calculatedLanguage"] != CODE or not tokens:
            continue
        good, forms = (page["sentenceCount"] or 0) >= 3, {}
        for token, tags in tokens.items():
            forms.setdefault(spelled(token), []).append((token, {t for t, n in tags.items() if n > 0}, sum(tags.values())))
        for word, found in forms.items():
            tagged = lambda wanted: any(tags & wanted for _, tags, _ in found)
            yes = (True, good, good and tagged(NOUN), good and tagged(ADJECTIVE), good and tagged(VERB), good and tagged(NOUN | ADJECTIVE),
                   good and any(tags & NOUN and token == token.lower() for token, tags, _ in found))
            yes = yes[:6] if CODE == "de" else yes
            row = result.setdefault(word, [0] * (len(yes) + (1 if CODE == "en" else 2)))
            for i, y in enumerate(yes):
                row[i] += y
            row[len(yes)] += sum(n for _, _, n in found)
            if CODE != "en":
                row[-1] += sum(n for token, _, n in found if "\u017f" in token or "\ufb05" in token)
    return vol, result


def against_scan(con, run):
    con.execute("CREATE TABLE s AS SELECT v.vol, v.english_pages, v.usable_pages, s.* FROM read_csv(%s, delim='\t', header=true, "
                "all_varchar=true, quote='') s JOIN read_parquet('%s/volumes.parquet') v USING (htid) WHERE v.status = 'read'" % (SCANS, run))
    n, different = con.execute("SELECT count(*), count(*) FILTER (english::INT <> english_pages OR usable::INT <> usable_pages) FROM s").fetchall()[0]
    main = con.execute("SELECT count(*) FROM read_parquet('%s/volumes.parquet') WHERE part = 'main' AND status = 'read'" % run).fetchall()[0][0]
    print("main volumes", main, "found in the scans", n, "page totals differ", different)
    bad = different + (main != n)
    for w in WORDS:
        have, wrong = con.execute("""SELECT count(p.vol), count(*) FILTER (coalesce(p.match_pages, 0) <> s.{w}_match::INT
            OR coalesce(p.noun_pages, 0) <> s.{w}_noun::INT OR coalesce(p.adjective_pages, 0) <> s.{w}_adjective::INT)
            FROM s LEFT JOIN (SELECT * FROM read_parquet('{run}/postings/*.parquet') WHERE word = '{w}') p USING (vol)""".format(
                w=w, run=run)).fetchall()[0]
        print(w, "volumes", have, "differ", wrong)
        bad += wrong
    return bad


def against_files(con, run, volumes, how_many):
    cuts = json.loads(Path(run, "cuts.json").read_text())
    chosen = sorted(random.Random(1).sample(range(len(cuts) + 1), min(how_many, len(cuts) + 1)))
    every = con.execute("SELECT vol, htid FROM read_parquet('%s/volumes.parquet') WHERE status = 'read' ORDER BY md5(htid || 'recount')%s" % (
        run, "" if volumes == "all" else " LIMIT %d" % int(volumes))).fetchall()
    compared = bad = 0
    with multiprocessing.get_context("spawn").Pool(int(os.environ.get("SLURM_CPUS_PER_TASK", "2"))) as pool:
        for i in range(0, len(every), 400):  # the counts of 400 volumes fit in memory
            some = some_volumes(con, run, every[i:i + 400], cuts, chosen, pool)
            compared, bad = compared + some[0], bad + some[1]
    print("recounted volumes", len(every), "stretches", len(chosen) if len(chosen) > 20 else chosen, "rows compared", compared,
          "volumes that differ", bad)
    return bad + (compared == 0)


def some_volumes(con, run, jobs, cuts, chosen, pool):
    index, compared, bad = {vol: {} for vol, _ in jobs}, 0, 0
    for r in con.execute("SELECT * FROM read_parquet(%s) WHERE vol IN (%s)" % (
            ["%s/postings/%03d.parquet" % (run, k) for k in chosen], ",".join(str(v) for v in index))).fetchall():
        if "?" not in r[0]:  # broken characters are stored as question marks
            if r[0] in index[r[1]]:
                raise ValueError("Volume %d has %r twice" % (r[1], r[0]))
            index[r[1]][r[0]] = list(r[2:])
    for vol, result in pool.imap_unordered(recount, jobs, chunksize=2):
        wanted = {w: n for w, n in result.items() if "?" not in w and w.isprintable() and bisect.bisect_right(cuts, w) in chosen}
        got = {w: n for w, n in index[vol].items() if w.isprintable()}
        compared += len(wanted)
        if wanted != got:
            bad += 1
            print("volume", vol, "differs", [(w, wanted.get(w), got.get(w)) for w in set(wanted) | set(got) if wanted.get(w) != got.get(w)][:3])
    return compared, bad


def main(run, volumes="200", stretches="6"):
    con = duckdb.connect()
    con.execute("SET threads=%d" % int(os.environ.get("SLURM_CPUS_PER_TASK", "2")))
    con.execute("SET memory_limit='%s'" % os.environ.get("DUCKDB_MEMORY", "6GB"))
    bad = (against_scan(con, run) if CODE == "en" else 0) + against_files(con, run, volumes, int(stretches))
    print("PASSED" if not bad else "FAILED")
    return bool(bad)


if __name__ == "__main__":
    sys.exit(main(*sys.argv[1:]))
