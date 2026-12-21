"""One-off 1700s coverage check, before the scheduled collector reaches 1700."""
import csv
import gzip
import os
from pathlib import Path

import sync
from collect import TERMS, collect
from files import CACHE, stub
from reconcile import lines


def cached(htid):
    for legacy in (False, True):
        path = CACHE / stub(htid.decode(), legacy)
        if path.is_file() and path.stat().st_size > 0:
            return True
    return False


def main():
    if not os.environ.get("SLURM_JOB_ID") or not Path("state/checked").exists():
        raise RuntimeError("Requires Slurm and the verified catalogue")
    if not all(Path("seed", t+"-1700s.json").is_file() for t in TERMS[1:]):
        raise RuntimeError("Missing input, no live requests allowed")
    if any(Path("raw", t+"-1700.tsv.gz").exists() for t in TERMS[1:]):
        raise RuntimeError("Already collecting this window")
    eligible = lines("state/1700.ids")
    if not 0 < len(eligible) <= 1000:
        raise ValueError("Unexpected catalogue size")
    # Keep intermediate files out of the main worker's queues. Publish raw
    # tables only after all transfers have finished. The worker rechecks paths.
    folder = Path("first")
    folder.mkdir()
    for sub in ("raw", "lists"):
        (folder/sub).mkdir()
    for sub in ("seed", "cache", "prior", "state"):
        (folder/sub).symlink_to("../"+sub)
    os.link("raw/democracy-1700.tsv.gz", "first/raw/democracy-1700.tsv.gz")
    os.chdir(str(folder))
    release = lines("prior/snapshot/2020.03.file_listing.txt")
    sync.SUPPLEMENT = lines("prior/results/missing-cache.txt")
    groups = {}
    raw = set()
    for term in TERMS:
        collect(term, 1700)
        count, ids, absent = sync.prepare(term, 1700, eligible, release)
        if absent:
            raise ValueError("Unreleased IDs for "+term)
        groups[term] = count, ids
        with gzip.open("raw/"+term+"-1700.tsv.gz", "rb") as src:
            raw.update(line.split(b"\t")[0] for line in src)
    del release
    union = set().union(*(ids for n, ids in groups.values()))
    before = {h for h in union if cached(h)}
    with open("state/early.tsv", "x") as ledger:
        sync.sync_batch(sorted(h.decode() for h in union-before), set(), [0, 0], ledger)
    after = {h for h in union if cached(h)}
    with open("early.csv", "w", newline="") as out:
        writer = csv.writer(out)
        writer.writerow(["term", "raw", "eligible", "cached_before", "cached_after", "missing"])
        groups["distinct"] = len(raw), union
        for term in TERMS + ["distinct"]:
            count, ids = groups[term]
            writer.writerow([term, count, len(ids), len(ids & before), len(ids & after), len(ids-after)])
    if union != after:
        raise RuntimeError("Incomplete 1700s coverage")
    for sub in ("lists", "raw"):
        for table in Path(sub).iterdir():
            dest = Path("..")/table
            if not dest.exists():
                os.link(str(table), str(dest))
    os.link("early.csv", "state/early.csv")
    print(Path("early.csv").read_text())


if __name__ == "__main__":
    main()
