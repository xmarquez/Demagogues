"""List every book from 1890 to 1991 with a page containing the noun democracy, with its catalogue details.

Usage: gzip -dc CATALOGUE | py marxism/pool.py SCAN OUT

SCAN has a volume ID, its usable pages and its democracy pages (gzipped, from the scan in authority/scan.py). The date
rule is the one in worksets/catalog.py. Serials are left out. The output is private: keep it in exports/.
"""
import gzip
import re
import sys

FIRST, LAST = 1890, 1991


def main(scan, out):
    pages = {}
    with gzip.open(scan, "rb") as f:
        for line in f:
            htid, usable, noun = line.rstrip(b"\r\n").split(b"\t")
            pages[htid] = (usable, noun)
    kept = 0
    with gzip.open(out, "wb", compresslevel=1) as o:
        o.write(b"htid\tbib\tyear\tplace\tauthor\ttitle\tusable\tdemocracy\n")
        for line in sys.stdin.buffer:
            htid = line[:line.find(b"\t")]
            if htid not in pages:
                continue
            x = line.rstrip(b"\r\n").split(b"\t")
            year = x[16].strip()
            printed = re.search(rb"[0-9]{4}", x[12])
            if x[18].strip() != b"eng" or x[19].strip() != b"BK" or not year.isdigit() or not printed:
                continue
            if not FIRST <= int(year) <= LAST or int(printed.group()) > int(year):
                continue
            author = x[25].strip() if len(x) > 25 else b""
            o.write(b"\t".join((htid, x[3], year, x[17].strip(), author, x[11]) + pages[htid]).replace(b'"', b"'") + b"\n")
            kept += 1
    print(len(pages), "scanned volumes with democracy;", kept, "books kept")


if __name__ == "__main__":
    main(*sys.argv[1:])
