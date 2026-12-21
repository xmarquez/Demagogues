"""One bounded, cache-only extraction task, with per-process accounting."""
import csv
import gzip
import os
import resource
import sys
import time

from pilot import extract

start = time.monotonic()
with open("results/draw.tsv") as f:
    draw = list(csv.DictReader(f, delimiter="\t"))
years = sorted(set(row["period"] for row in draw))
task = int(sys.argv[1])
year = years[task // 16]
shard = task % 16
rows = [r for r in draw if r["period"] == year and int(r["shard"]) == shard]
assert rows
original = extract.locate
cache = extract.CACHE
supplement = os.path.abspath("previous/topup")


def locate(htid):
    extract.CACHE = cache
    path = original(htid)
    if path is None:
        extract.CACHE = supplement
        path = original(htid)
    return path


extract.locate = locate
base = "results/shard-%02d-%s" % (shard, year)
if os.path.exists(base + ".tsv"):
    raise RuntimeError("Shard already finished")
with open(base + ".tsv.part", "w") as audit, gzip.open(
        base + ".gz.part", "wt", compresslevel=1, encoding="utf-8") as dest:
    for i, row in enumerate(rows, 1):
        status, eligible, positive, emitted = extract.extract(row, dest)
        if status != "read":
            raise RuntimeError("Missing from cache and supplement: " + row["htid"])
        print(row["htid"], eligible, positive, emitted, sep="\t", file=audit)
        if i % 100 == 0:
            print(year, shard, i, "CPU fraction", round(time.process_time() / (time.monotonic()-start), 3),
                  "peak KiB", resource.getrusage(resource.RUSAGE_SELF).ru_maxrss, flush=True)
os.replace(base + ".gz.part", base + ".gz")
os.replace(base + ".tsv.part", base + ".tsv")
print(year, shard, len(rows), "complete", resource.getrusage(resource.RUSAGE_SELF).ru_maxrss)
