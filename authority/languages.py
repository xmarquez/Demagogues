"""List the volumes in other languages, so that they can be downloaded while the mirror lasts.

Usage: languages.py fre ger. Takes every volume with that catalogue language and a catalogue year from 1700 to 2019 that is in the
2020.03 release. Unlike the English list it doesn't filter on the imprint: corpus/dates.py judges dates later. Books come first, then
serials (catalogue format SE). Each comes in bands of about 200,000 volumes, made of whole catalogue records in random order and mixing
the languages, so a download cut short still leaves complete records for a random sample. Needs links to `catalogue.txt.gz` (the 2023
file) and `release.txt`.
"""
import gzip
import re
import sys
from collections import Counter
from concurrent.futures import ThreadPoolExecutor
from pathlib import Path

from common import log, save
from extra import bands, cached
from files import stub


def volume(line, languages):
    """(htid, record, year, language, format) for a volume to download, or None."""
    fields = line.rstrip(b"\r\n").split(b"\t")
    if len(fields) < 20 or fields[18].strip().decode("ascii", "replace") not in languages:
        return None
    year = fields[16].strip()
    if not year.isdigit() or not 1700 <= int(year) <= 2019:
        return None
    return tuple(x.decode() for x in (fields[0], fields[3], year, fields[18].strip(), fields[19].strip()))


def order(rows):
    """(band, language, htid) for volumes to download. rows: (htid, record, year, language, format). Books come before serials."""
    listed, first = [], 0
    for serial in (False, True):
        some = [r for r in rows if (r[4] == "SE") == serial]
        band = bands([(r[1], r[0]) for r in some])
        # Within a band, path order keeps neighbouring files together on the server's disk.
        listed += sorted(((first + band[r[1]], r[3], r[0]) for r in some), key=lambda x: (x[0], stub(x[2])))
        first = max((b for b, _, _ in listed), default=-1) + 1
    return listed


def main(languages):
    with gzip.open("catalogue.txt.gz") as f:
        rows = [v for v in (volume(line, languages) for line in f) if v]
    paths = {stub(r[0]) for r in rows}
    if len(paths) != len(rows):
        raise ValueError("A volume is listed twice")
    with open("release.txt") as f:
        released = paths.intersection(line.rstrip() for line in f)
    with ThreadPoolExecutor(8) as pool:
        groups = [[r[0] for r in rows[i:i + 4096]] for i in range(0, len(rows), 4096)]
        here = [h for group in pool.map(cached, groups) for h in group]
    full = [r + (int(stub(r[0]) in released), int(h)) for r, h in zip(rows, here)]
    save("state/languages.tsv", "htid bib year language format released cached", full)
    listed = order([r[:5] for r in full if r[5] and not r[6]])
    counts = Counter((b, g) for b, g, _ in listed)
    save("state/bands.tsv", "band language volumes", sorted(k + (n,) for k, n in counts.items()))
    save("state/missing.tsv", "htid", ((h,) for _, _, h in listed))
    log("catalogue", len(rows), "released", len(released), "already cached", sum(here), "to download", len(listed))
    log("by language and format", sorted(Counter((r[3], r[4]) for r in full if r[5]).items()))


if __name__ == "__main__":
    if Path("state/missing.tsv").exists():
        raise SystemExit("The list is already frozen")
    if not sys.argv[1:] or not all(re.match("[a-z]{3}$", a) for a in sys.argv[1:]):
        raise SystemExit("Give catalogue language codes, such as fre ger")
    main(set(sys.argv[1:]))
