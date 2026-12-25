"""Build the table of volumes: one row for each volume in the index's language with a catalogue year from 1700 to 2019.

Usage, in the container: volumes.py. Needs links to catalogue.txt.gz (2023), release.txt (2020.03) and order/ (the frozen
random order), which only English has. In other languages every volume in the release is in the main part. Writes volumes.parquet and refuses
to replace a finished table.
"""
import hashlib
import multiprocessing
import os
import subprocess
import sys
from itertools import islice
from pathlib import Path

import duckdb
import pyarrow as pa
import pyarrow.parquet as pq

from dates import best_year, imprint_years, is_open, label_years, reprint_of
from language import LANGUAGE

SEED = "corpus-20261223"
CHUNK = 20000
SCHEMA = pa.schema([(n, pa.string()) for n in (
    "htid", "bib", "path", "title", "author", "imprint", "label", "place", "format")] + [("us_gov", pa.bool_()), ("imprint_open", pa.bool_())] + [
    (n, pa.int16()) for n in ("rights_year", "imprint_first", "imprint_last", "label_first", "label_last", "best_year")] + [
    (n, pa.string()) for n in ("date_source", "date_confidence", "date_flag")] + [("reprint_of", pa.int16()), ("random_key", pa.int64())])


def stub(htid):
    """Path of a volume in the release. The same rule as worksets/files.py."""
    ns, code = htid.split(".", 1)
    key = code.replace(":", "+").replace("/", "=").replace(".", ",")
    return ns + "/" + key[::3] + "/" + ns + "." + key + ".json.bz2"


def random_key(bib):
    """A fixed random number for each catalogue record, for sampling any filtered set of records."""
    return int.from_bytes(hashlib.sha256((SEED + bib).encode()).digest()[:8], "big") >> 1


def row(line):
    f = line.decode("utf-8", "replace").rstrip("\r\n").split("\t")
    if len(f) < 20 or f[18].strip() != LANGUAGE.catalogue:
        return None
    year = f[16].strip()
    if not (year.isascii() and year.isdigit()) or not 1700 <= int(year) <= 2019:
        return None
    label, imprint, form = label_years(f[4]), imprint_years(f[12]), f[19].strip()
    best = best_year(int(year), form == "SE", label, imprint, is_open(f[12]))
    first = reprint_of(f[4], int(year), best[0])
    if first:
        best = best[:2] + ("low", "reprint of an earlier issue")
    return (f[0], f[3], stub(f[0]), f[11], f[25] if len(f) > 25 else "", f[12], f[4], f[17].strip(), form, f[15].strip() == "1",
            is_open(f[12]), int(year), *imprint, *label, *best, first, random_key(f[3]))


def table(lines):
    rows = [r for r in map(row, lines) if r]
    return pa.table([pa.array(c, t) for c, t in zip(zip(*rows), SCHEMA.types)], SCHEMA) if rows else None


def parse(out, workers):
    source = subprocess.Popen(["zcat", "catalogue.txt.gz"], stdout=subprocess.PIPE)
    chunks = iter(lambda: list(islice(source.stdout, CHUNK)), [])
    # DuckDB and Arrow use threads, so start clean processes instead of copying this one.
    with source.stdout, multiprocessing.get_context("spawn").Pool(workers) as pool, pq.ParquetWriter(out, SCHEMA, compression="zstd") as writer:
        for t in pool.imap(table, chunks):
            if t is not None:
                writer.write_table(t)
    if source.wait():
        raise RuntimeError("The catalogue could not be read to the end")


JOIN = """
COPY (
  WITH frozen AS (FROZEN),
  released AS (SELECT DISTINCT path FROM read_csv('release.txt', delim='\t', header=false, quote='', columns={'path': 'VARCHAR'})),
  repeating AS (SELECT bib FROM parsed WHERE format <> 'SE' GROUP BY bib HAVING count(DISTINCT label_first) >= 3),
  joined AS (
    SELECT p.* EXCLUDE (path), o.order_decade, o.rank, o.turn,
           CASE WHEN o.htid IS NOT NULL OR ALL_MAIN AND r.path IS NOT NULL THEN 'main' WHEN r.path IS NOT NULL THEN 'supplement' ELSE 'not in release' END AS part,
           CASE WHEN p.format = 'SE' THEN 'serial' WHEN s.bib IS NOT NULL THEN 'repeating set' ELSE 'book' END AS serial_type
    FROM parsed p LEFT JOIN frozen o USING (htid) LEFT JOIN released r USING (path) LEFT JOIN repeating s USING (bib))
  SELECT CAST(row_number() OVER (ORDER BY part = 'not in release', part = 'supplement', order_decade, rank, turn, random_key, bib, htid)
              AS INTEGER) AS vol, *
  FROM joined ORDER BY vol
) TO '%s' (FORMAT parquet, COMPRESSION zstd)
"""


FROZEN = """SELECT htid, CAST(regexp_extract(filename, '(\\d{4})\\.tsv\\.gz$', 1) AS SMALLINT) AS order_decade,
           CAST(rank AS INTEGER) AS rank, CAST(turn AS INTEGER) AS turn
    FROM read_csv('order/*.tsv.gz', delim='\t', header=true, all_varchar=true, quote='', filename=true)"""
NOT_FROZEN = "SELECT ''::VARCHAR AS htid, NULL::SMALLINT AS order_decade, NULL::INTEGER AS rank, NULL::INTEGER AS turn WHERE false"


def main():
    if Path("volumes.parquet").exists():
        raise SystemExit("volumes.parquet is finished. Build a new version in a new folder.")
    workers = int(os.environ.get("SLURM_CPUS_PER_TASK", "2"))
    parse("state/parsed.parquet", workers)
    con = duckdb.connect()
    con.execute("SET threads=%d" % workers)
    con.execute("SET memory_limit='%s'" % os.environ.get("DUCKDB_MEMORY", "8GB"))
    con.execute("SET temp_directory='state/tmp'")
    con.execute("CREATE VIEW parsed AS SELECT * FROM read_parquet('state/parsed.parquet')")
    english = LANGUAGE.catalogue == "eng"
    if english != Path("order").exists():
        raise SystemExit("order/ belongs to the English index")
    con.execute(JOIN.replace("FROZEN", FROZEN if english else NOT_FROZEN).replace("ALL_MAIN", str(not english)) % "state/volumes.part")
    ask = lambda q: con.execute(q.replace("VOLUMES", "read_parquet('state/volumes.part')")).fetchall()
    rows, ids = ask("SELECT count(*), count(DISTINCT htid) FROM VOLUMES")[0]
    expected = con.execute("SELECT count(*) FROM parsed").fetchall()[0][0]
    if not rows == ids == expected:
        raise ValueError("Rows %d, volumes %d, expected %d" % (rows, ids, expected))
    os.replace("state/volumes.part", "volumes.parquet")
    os.remove("state/parsed.parquet")
    print("volumes", rows)
    for r in ask("SELECT part, count(*), count(DISTINCT bib) FROM read_parquet('volumes.parquet') GROUP BY part ORDER BY part"):
        print(*r, sep="\t")


if __name__ == "__main__":
    sys.exit(main())
