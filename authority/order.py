"""Freeze a random order of catalogue records in each decade, then list the first tranche of volumes.

Every eligible record gets a place in the order, whatever words it contains and whether or not it is cached.
Walking down the order and keeping the volumes that contain a word gives a random sample of that word's workset.
"""
import gzip
import random
import sys
from collections import defaultdict
from concurrent.futures import ThreadPoolExecutor
from pathlib import Path

from common import SEED, YEARS, find, log, save
from files import stub


def shuffled(year, volumes):
    """Records in random order, each with its volumes in random order. volumes: (htid, bib) pairs."""
    groups = defaultdict(list)
    for htid, bib in volumes:
        groups[bib].append(htid)
    rng = random.Random("%s-%d" % (SEED, year))
    keys = sorted(groups)
    rng.shuffle(keys)
    for rank, key in enumerate(keys, 1):
        ids = sorted(groups[key])
        rng.shuffle(ids)
        for turn, htid in enumerate(ids, 1):
            yield rank, turn, key, htid


def main(per_decade):
    catalogue = {}
    for y in YEARS:
        with open("catalogue/%d.tsv" % y) as f:
            pairs = [line.rstrip("\n").split("\t") for line in f]
        catalogue[y] = [(h, b) for h, b in pairs if b]
    wanted = {stub(h): None for y in YEARS for h, b in catalogue[y]}
    released = set()
    with open("release.txt") as f:
        for line in f:
            path = line.rstrip()
            if path in wanted:
                released.add(path)
    del wanted
    tranche, summary = [], []
    for y in YEARS:
        kept = [(h, b) for h, b in catalogue[y] if stub(h) in released]
        records = 0
        with gzip.open("order/%d.tsv.gz.part" % y, "wt", compresslevel=3) as out:
            out.write("rank\tturn\tbib\thtid\n")
            for rank, turn, bib, htid in shuffled(y, kept):
                out.write("%d\t%d\t%s\t%s\n" % (rank, turn, bib, htid))
                records = rank
                if turn == 1 and rank <= per_decade:
                    tranche.append((y, rank, bib, htid))
        Path("order/%d.tsv.gz.part" % y).rename("order/%d.tsv.gz" % y)
        summary.append((y, len(catalogue[y]), len(kept), records))
        log(*summary[-1])
    with ThreadPoolExecutor(8) as pool:
        here = list(pool.map(lambda r: find(r[3]) is not None, tranche, chunksize=256))
    save("state/decades.tsv", "year catalogue released records", summary)
    save("state/tranche.tsv", "year rank bib htid", tranche)
    # Path order keeps neighbouring files together on the server's disk.
    missing = sorted((r[3] for r, ok in zip(tranche, here) if not ok), key=stub)
    save("state/missing.tsv", "htid", ((h,) for h in missing))
    log("tranche", len(tranche), "missing", len(missing))


if __name__ == "__main__":
    if Path("state/tranche.tsv").exists():
        raise SystemExit("The order is already frozen")
    main(int(sys.argv[1]))
