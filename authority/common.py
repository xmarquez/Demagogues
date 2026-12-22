"""Shared settings. Run from the private run folder on Rapoi (Python 3.6)."""
import csv
import os
from pathlib import Path

import files
from collect import YEARS, log

# HTRC's mirror of the 2020.03 release. The usual address stopped serving it in December 2026.
files.SERVER = "queenpalm.ischool.illinois.edu::features-2020.03/"
SEED = "authority-20261222"


def save(path, fields, rows):
    part = Path(str(path) + ".part")
    with part.open("w") as f:
        w = csv.writer(f, delimiter="\t", lineterminator="\n")
        w.writerow(fields.split())
        w.writerows(rows)
    os.replace(str(part), str(path))


def rows(path):
    with open(str(path)) as f:
        yield from csv.DictReader(f, delimiter="\t")


def find(htid):
    """Path of a cached volume under either file naming, or None."""
    for legacy in (False, True):
        path = files.CACHE / files.stub(htid, legacy)
        if path.is_file() and path.stat().st_size > 0:
            return path
