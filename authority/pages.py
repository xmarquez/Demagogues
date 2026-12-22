"""Read the chosen books and build each decade's page matrix, with the main study's own code (pilot/extract.py, pilot/matrix.py).

    pages.py extract BATCH TASK SIDE     one shard of one word and decade
    pages.py pack BATCH TASK SIDE        join a decade's shards

The one difference: a page is positive for "authoritarian" if the word is tagged as an adjective or a noun.
"""
import csv
import gzip
import os
import sys
import time
from pathlib import Path

from pilot import extract, matrix

NOUNS = frozenset(extract.TAGS)


def tags_for(word):
    return NOUNS | {"JJ", "JJR", "JJS"} if word == "authoritarian" else NOUNS


def plan(item):
    with open("design/" + item + "/plan.tsv") as f:
        return next(csv.DictReader(f, delimiter="\t"))


def read(item, shard):
    word, year = item.split("-")
    extract.TAGS = tags_for(word)
    with open("design/" + item + "/draw.tsv") as f:
        rows = [r for r in csv.DictReader(f, delimiter="\t") if int(r["shard"]) == shard]
    os.makedirs("results/%s/results" % item, exist_ok=True)
    base = "results/%s/results/shard-%02d-%s" % (item, shard, year)
    if os.path.isfile(base + ".tsv") and os.path.isfile(base + ".gz"):
        return
    began = time.monotonic()
    with open(base + ".tsv.part", "w") as counts, gzip.open(base + ".gz.part", "wt", encoding="utf8", compresslevel=1) as out:
        for r in rows:
            status, n, p, e = extract.extract(r, out, word)
            if status != "read":
                raise RuntimeError("A chosen volume is missing")
            print(r["htid"], n, p, e, sep="\t", file=counts)
    for ext in (".gz", ".tsv"):
        os.replace(base + ext + ".part", base + ext)
    print(item, shard, len(rows), "seconds", round(time.monotonic() - began), flush=True)


def pack(item):
    shards = int(plan(item)["shards"])
    os.chdir("results/" + item)
    if not Path("ready").exists():
        matrix.build(item.split("-")[1], shards)
        Path("ready").touch()


if __name__ == "__main__":
    mode, batch, task, side = sys.argv[1:]
    items = Path("state", batch, "items").read_text().split()
    jobs = items if mode == "pack" else [(i, s) for i in items for s in range(int(plan(i)["shards"]))]
    n = 2 * int(task) + int(side)
    if n < len(jobs):
        pack(jobs[n]) if mode == "pack" else read(*jobs[n])
