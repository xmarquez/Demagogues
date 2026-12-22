"""List the English books or serials that the date filter leaves out, so that they can be downloaded while the mirror lasts.

These have a catalogue year from 1700 to 2019, but their imprint has no year or a later one, so worksets/catalog.py rejects
them. They stay outside the frozen order: they are a supplement, not part of any random sample drawn from it.

Usage: extra.py [books|serials]. Serials are those with catalogue format SE. The list comes in bands of about 200,000
volumes, made of whole catalogue records in random order, so a download cut short still leaves complete records for a random
sample. Needs links to `catalogue.txt.gz` (the 2023 file) and `release.txt`.
"""
import gzip
import random
import re
import sys
from collections import Counter
from concurrent.futures import ThreadPoolExecutor
from pathlib import Path

from catalog import period
from common import SEED, find, log, save
from files import stub

BAND = 200000


def left_out(line, serials=False):
    """(htid, record, year, first imprint year, format) for a volume the filter rejects because of its imprint, or None."""
    fields = line.rstrip(b"\r\n").split(b"\t")
    if len(fields) < 20 or fields[18].strip() != b"eng" or (fields[19].strip() == b"SE") != serials:
        return None
    year = fields[16].strip()
    if not year.isdigit() or not 1700 <= int(year) <= 2019 or period(fields) is not None:
        return None
    first = re.search(rb"[0-9]{4}", fields[12])
    return tuple(x.decode() for x in (fields[0], fields[3], year, first.group() if first else b"", fields[19].strip()))


def bands(volumes):
    """The band of each catalogue record. volumes: (record, htid) pairs."""
    sizes = Counter(bib for bib, _ in volumes)
    records = sorted(sizes)
    random.Random(SEED + "-extra").shuffle(records)
    band, before = {}, 0
    for bib in records:
        band[bib] = before // BAND
        before += sizes[bib]
    return band


def cached(ids):
    return [find(h) is not None for h in ids]


def main(kind="books"):
    with gzip.open("catalogue.txt.gz") as f:
        books = [b for b in (left_out(line, kind == "serials") for line in f) if b]
    paths = {stub(b[0]) for b in books}
    if len(paths) != len(books):
        raise ValueError("A volume is listed twice")
    with open("release.txt") as f:
        released = paths.intersection(line.rstrip() for line in f)
    with ThreadPoolExecutor(8) as pool:
        # In groups: one task per volume would take gigabytes for a list this long.
        groups = [[b[0] for b in books[i:i + 4096]] for i in range(0, len(books), 4096)]
        here = [h for group in pool.map(cached, groups) for h in group]
    rows = [b + (int(stub(b[0]) in released), int(h)) for b, h in zip(books, here)]
    save("state/supplement.tsv", "htid bib year imprint format released cached", rows)
    wanted = [(r[1], r[0]) for r in rows if r[5] and not r[6]]
    band = bands(wanted)
    # Within a band, path order keeps neighbouring files together on the server's disk.
    missing = sorted(wanted, key=lambda w: (band[w[0]], stub(w[1])))
    save("state/bands.tsv", "band volumes", sorted(Counter(band[bib] for bib, _ in missing).items()))
    save("state/missing.tsv", "htid", ((h,) for _, h in missing))
    log(kind, len(books), "records", len({b[1] for b in books}), "released", len(released), "already cached", sum(here), "to download", len(missing))
    log("no imprint year", sum(not b[3] for b in books), "formats", Counter(b[4] for b in books).most_common())
    log("by half century", sorted(Counter(int(b[2]) // 50 * 50 for b in books).items()))


if __name__ == "__main__":
    if Path("state/missing.tsv").exists():
        raise SystemExit("The list is already frozen")
    if sys.argv[1:] not in ([], ["books"], ["serials"]):
        raise SystemExit("Choose books or serials")
    main(*sys.argv[1:])
