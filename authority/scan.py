"""Count, for each volume, the pages that contain each word. This replaces HTRC's search.

Usage: scan.py SHARD SHARDS [TOP]. A run folder with a tranche scans that. Any other folder scans every volume the
tranche left out; TOP then limits it to the first TOP records of each decade, for a trial saved apart. `match` repeats the old search: any capitalisation on an English page. `use` counts pages
the readers can use: English, three or more sentences, with the word tagged as a noun or an adjective.
"""
import bz2
import csv
import gzip
import json
import os
import sys
import time
from itertools import islice

from common import YEARS, find, log, rows, save

TRANCHE = 20000  # records per decade that gave their first volume to the first scan

WORDS = ("authority", "authorities", "authoritarian", "authoritarians", "authoritarianism", "democracy", "liberty",
         "freedom")


def count(book):
    """English pages, usable pages, and per word the matching, noun and adjective pages."""
    english = usable = 0
    match, noun, adjective = ({w: 0 for w in WORDS} for _ in range(3))
    for page in book["features"]["pages"]:
        if page.get("calculatedLanguage") != "en":
            continue
        english += 1
        good = int(page.get("sentenceCount") or 0) >= 3
        usable += good
        seen, nouns, adjectives = set(), set(), set()
        for token, tags in ((page.get("body") or {}).get("tokenPosCount") or {}).items():
            word = token.lower()
            if word in match:
                seen.add(word)
                if good and any(tags.get(t, 0) > 0 for t in ("NN", "NNP", "NNS")):
                    nouns.add(word)
                if good and any(tags.get(t, 0) > 0 for t in ("JJ", "JJR", "JJS")):
                    adjectives.add(word)
        for found, totals in ((seen, match), (nouns, noun), (adjectives, adjective)):
            for word in found:
                totals[word] += 1
    return [english, usable] + [n for w in WORDS for n in (match[w], noun[w], adjective[w])]


def volumes(top=None):
    """Year, rank and htid of each volume to scan, one at a time: the full list is too long to hold in memory."""
    if os.path.exists("state/tranche.tsv"):
        for r in rows("state/tranche.tsv"):
            yield r["year"], r["rank"], r["htid"]
        return
    for y in YEARS:
        with gzip.open("order/%d.tsv.gz" % y, "rt") as f:
            lines = csv.reader(f, delimiter="\t")
            if next(lines) != ["rank", "turn", "bib", "htid"]:
                raise ValueError("Unexpected columns in the order for %d" % y)
            for rank, turn, _, htid in lines:
                if top and int(rank) > top:
                    break
                if turn != "1" or int(rank) > TRANCHE:
                    yield str(y), rank, htid


def main(shard, shards, top=None):
    folder = "trial" if top else "scan"
    os.makedirs("%s/%d" % (folder, shards), exist_ok=True)
    out = "%s/%d/%04d.tsv" % (folder, shards, shard)
    if os.path.exists(out):
        return
    began, table, absent, damaged = time.monotonic(), [], set(), []
    mine = list(islice(volumes(top), shard, None, shards))
    log("shard", shard, "listed", len(mine), "seconds", round(time.monotonic() - began))
    for year, rank, htid in mine:
        path = find(htid)
        if path is None:
            absent.add(htid)
            continue
        try:
            book = json.loads(bz2.decompress(path.read_bytes()).decode("utf-8"))
            if book["htid"] != htid:
                raise ValueError("holds another volume")
            table.append([year, rank, htid] + count(book))
        except (OSError, ValueError, KeyError, EOFError) as e:
            damaged.append((year, rank, htid, repr(e)[:200]))
    log("shard", shard, "volumes", len(table), "absent", len(absent), "damaged", len(damaged), "seconds", round(time.monotonic() - began),
        "cpu", round(time.process_time()))
    with open("state/failed.tsv") as f:
        unexplained = absent - {line.split("\t")[0] for line in f}
    if unexplained:
        raise SystemExit("%d volumes have not been downloaded yet. Nothing saved." % len(unexplained))
    if len(damaged) > max(1, len(mine) // 1000):
        raise SystemExit("%d volumes could not be read. Nothing saved." % len(damaged))
    if damaged:  # listed beside the shard, so that a few bad files don't cost an hour's work
        save(out[:-4] + ".damaged", "year rank htid error", damaged)
    fields = "year rank htid english usable " + " ".join(
        "%s_%s" % (w, k) for w in WORDS for k in ("match", "noun", "adjective"))
    save(out, fields, table)


if __name__ == "__main__":
    main(*map(int, sys.argv[1:]))
