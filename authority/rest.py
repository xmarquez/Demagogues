"""List every eligible volume that is not cached yet, for a download that stays useful if it is cut short.

Volumes come in bands of 20,000 records per decade, following the frozen random order. Each finished band therefore
leaves complete records for a random sample of books. Within a band, path order keeps the server's reads close together.
"""
import gzip
import os
import subprocess
from collections import Counter
from pathlib import Path

import files
from common import YEARS, log, save

BAND = 20000


def cached():
    """File names in the cache, from one directory walk."""
    walk = subprocess.Popen(["find", str(files.CACHE.resolve()), "-type", "f", "-name", "[!.]*" + files.SUFFIX,
                             "-printf", "%f\\n"], stdout=subprocess.PIPE)
    names = {line.rstrip().decode() for line in walk.stdout}
    if walk.wait():
        raise RuntimeError("Could not read the cache")
    return names


def wanted(names, years=YEARS):
    """(band, path, htid) for each volume whose file is absent under both namings."""
    for y in years:
        with gzip.open("order/%d.tsv.gz" % y, "rt") as f:
            next(f)
            for line in f:
                rank, _, _, htid = line.rstrip("\n").split("\t")
                path = files.stub(htid)
                if os.path.basename(path) not in names and os.path.basename(files.stub(htid, True)) not in names:
                    yield (int(rank) - 1) // BAND, path, htid


if __name__ == "__main__":
    if Path("state/missing.tsv").exists():
        raise SystemExit("The list is already frozen")
    names = cached()
    log("cached files", len(names))
    missing = sorted(wanted(names))
    bands = Counter(band for band, _, _ in missing)
    save("state/bands.tsv", "band volumes", sorted(bands.items()))
    save("state/missing.tsv", "htid", ((htid,) for _, _, htid in missing))
    log("missing", len(missing), "bands", len(bands), "first bands", sorted(bands.items())[:4])
