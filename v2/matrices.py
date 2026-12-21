"""Build the two requested decadal matrices concurrently from completed shards."""
import csv
import concurrent.futures
import os
from pathlib import Path
import sys
from pilot.matrix import build


def make(plan):
    year, n = int(plan["year"]), int(plan["shards"])
    if not n:
        raise RuntimeError("Reuse the archived matrix for this decade")
    done = Path("results/%s.complete" % year)
    if done.exists():
        return
    for s in range(n):
        base = "results/shard-%02d-%d" % (s,year)
        for suffix in (".sha256",".gz",".tsv"):
            if not Path(base+suffix).is_file():
                raise RuntimeError("Unfinished extraction "+base)
    if Path("results/topup-%s.gz" % year).exists():
        raise RuntimeError("Unexpected extra input")
    build(year,n)
    done.write_text(str(n)+"\n")


if __name__ == "__main__":
    with open("design/plan.csv") as src:
        periods = {row["year"]:row for row in csv.DictReader(src)}
    ids = sys.argv[1:]
    assert ids and len(ids)==len(set(ids))
    with concurrent.futures.ProcessPoolExecutor(2) as workers:
        list(workers.map(make,[periods[y] for y in ids]))
