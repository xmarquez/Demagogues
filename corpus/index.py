"""Build the word index. Run each step in the container, from the run folder on scratch.

    index.py sample RUN main|serials N [HTID ...]   choose random volumes for a trial
    index.py strata RUN N [HTID ...]                or up to N books and N serials from every decade, with weights
    index.py everything RUN                         or list every volume in the release, main and supplement
    index.py stretches RUN HOW_MANY                 divide the alphabet into stretches with similar numbers of rows
    index.py read RUN PART PARTS                    count every word in this part's volumes
    index.py settle RUN                             join the facts found in the files to the list, and withdraw new years that the text rules out
    index.py sort RUN STRETCH PARTS                 collect one stretch from every part, sorted by word and volume, and list its words
    index.py finish RUN                             check the totals and write totals and manifest

RUN is a folder. Finished pieces are skipped, so any step can be repeated. Everything it writes is private.
"""
import array
import bisect
import bz2
import hashlib
import json
import os
import re
import resource
import shutil
import sys
import time
from collections import Counter
from pathlib import Path

import duckdb
import orjson
import pyarrow as pa
import pyarrow.parquet as pq

import files
import language
from count import COUNTS, FACTS, PAGES, WIDTH, count

POSTINGS = pa.schema([("word", pa.string()), ("vol", pa.int32())] + [(c, pa.int32()) for c in COUNTS])
INFO = pa.schema([("vol", pa.int32()), ("status", pa.string()), ("error", pa.string()), ("features_year", pa.int32())] + [
    (c, pa.int32()) for c in FACTS + ("distinct_words",)] + [
    ("words", pa.int64()), ("file_bytes", pa.int64())])
RUN_ROWS = int(os.environ.get("RUN_ROWS", "8000000"))  # rows sorted in memory at a time


def database():
    con = duckdb.connect()
    con.execute("SET threads=%d" % int(os.environ.get("SLURM_CPUS_PER_TASK", "2")))
    con.execute("SET memory_limit='%s'" % os.environ.get("DUCKDB_MEMORY", "4GB"))
    con.execute("SET temp_directory='%s'" % os.environ.get("DUCKDB_TEMP", "state/tmp-%s-%d" % (
        os.environ.get("SLURM_JOB_ID", "local"), os.getpid())))  # process numbers repeat across nodes
    con.execute("SET preserve_insertion_order=false")
    return con


def ask(con, sql):
    return con.execute(sql).fetchall()


def find(htid):
    for legacy in (False, True):
        path = files.CACHE / files.stub(htid, legacy)
        if path.is_file() and path.stat().st_size > 0:
            return path


def load(data):
    try:
        return orjson.loads(data)
    except orjson.JSONDecodeError:  # half a character, which orjson refuses
        return json.loads(data.decode("utf-8"))


def words_array(words):
    try:
        return pa.array(words, pa.string())
    except (UnicodeEncodeError, pa.ArrowInvalid):
        # Two broken words could become the same. They are noise, and the rows stay separate.
        return pa.array([w.encode("utf-8", "replace") for w in words], pa.binary()).cast(pa.string())


def rows_table(vol, total):
    """Unpack one volume's counts into a table."""
    packed = array.array("I", b"".join([n.to_bytes(WIDTH, "little") for n in total.values()]))
    n = len(total)
    column = lambda values: pa.Array.from_buffers(pa.int32(), n, [None, pa.py_buffer(values)])
    return pa.Table.from_arrays([words_array(list(total)), column(array.array("i", [vol]) * n)] + [
        column(packed[i::len(COUNTS)]) for i in range(len(COUNTS))], schema=POSTINGS)


def save_list(run, rows):
    """rows: (vol, htid, best year, catalogue year, weight). The weight is how many volumes in the release each one stands for."""
    columns = list(zip(*rows))
    types = dict(vol=pa.int32(), htid=pa.string(), best_year=pa.int32(), rights_year=pa.int32(), weight=pa.float64())
    pq.write_table(pa.table({"place": pa.array(range(1, len(rows) + 1), pa.int32()), **{
        name: pa.array(values, t) for (name, t), values in zip(types.items(), columns)}}), run + "/list.parquet")
    print("listed", len(rows))


def sample(run, group, n, *named):
    """Random volumes, plus any named ones at the end for checks."""
    os.makedirs(run, exist_ok=True)
    con = database()
    where = {"main": "part = 'main'", "serials": "part = 'supplement' AND serial_type = 'serial'"}[group]
    base = "SELECT vol, htid, best_year, rights_year, NULL FROM read_parquet('volumes.parquet') WHERE "
    chosen = []
    for r in con.execute(base + where + " ORDER BY md5(htid || 'corpus trial')").fetchall():
        if group == "main" or find(r[1]):  # serials are still arriving, in random order
            chosen.append(r)
        if len(chosen) == int(n):
            break
    for htid in named:
        chosen += [r for r in con.execute(base + "htid = ?", [htid]).fetchall() if r not in chosen]
    save_list(run, chosen)


def strata(run, n, *named):
    """Up to n volumes marked as books and n others from every decade of catalogue years, plus any named ones, which get no weight."""
    os.makedirs(run, exist_ok=True)
    con = database()
    chosen = con.execute("""
        SELECT vol, htid, best_year, rights_year, count(*) OVER cell / least(count(*) OVER cell, %d) FROM read_parquet('volumes.parquet')
        WHERE part <> 'not in release' WINDOW cell AS (PARTITION BY rights_year // 10, serial_type = 'book')
        QUALIFY row_number() OVER (PARTITION BY rights_year // 10, serial_type = 'book' ORDER BY md5(htid || 'corpus trial')) <= %d
        ORDER BY md5(htid || 'corpus trial')""" % (int(n), int(n))).fetchall()
    have = {r[0] for r in chosen}
    for htid in named:
        chosen += [r for r in con.execute("SELECT vol, htid, best_year, rights_year, NULL FROM read_parquet('volumes.parquet') WHERE htid = ?",
                                          [htid]).fetchall() if r[0] not in have]
    save_list(run, chosen)


def everything(run):
    """Every volume that should be on scratch, in random order so that all parts take about as long."""
    os.makedirs(run, exist_ok=True)
    if Path(run, "list.parquet").exists():
        return
    con = database()
    con.execute("COPY (SELECT row_number() OVER (ORDER BY md5(htid || 'corpus full'))::INTEGER AS place, vol, htid, best_year::INTEGER AS "
                "best_year, rights_year::INTEGER AS rights_year, 1.0::DOUBLE AS weight FROM read_parquet('volumes.parquet') WHERE part <> 'not in release' ORDER BY place) TO '%s/list.part' "
                "(FORMAT parquet, COMPRESSION zstd)" % run)
    os.replace(run + "/list.part", run + "/list.parquet")
    print("listed", pq.read_metadata(run + "/list.parquet").num_rows)


def listed(run, part=0, parts=1):
    """This part's volumes. The full list is too long for every task to hold."""
    con = database()
    todo = ask(con, "SELECT vol, htid, best_year, rights_year FROM read_parquet('%s/list.parquet') WHERE (place - 1) %% %d = %d ORDER BY place" % (
        run, parts, part))
    con.close()
    return todo


def stretches(run, how_many, volumes=200):
    volumes = int(volumes)
    n, rows = pq.read_metadata(run + "/list.parquet").num_rows, Counter()
    for vol, htid, year, catalogue in listed(run, 0, max(1, n // volumes)):
        rows.update(count(load(bz2.decompress(find(htid).read_bytes())), year)[1].keys())
    share, reached, cuts = sum(rows.values()) / int(how_many), 0, []
    for word in sorted(rows):
        if reached >= share * (len(cuts) + 1) and len(cuts) < int(how_many) - 1:
            cuts.append(word)
        reached += rows[word]
    Path(run, "cuts.json").write_text(json.dumps(cuts))
    print("stretches", len(cuts) + 1, "sampled rows", reached)


def read(run, part, parts):
    files.space()  # stops if scratch is nearly full
    out, tmp = Path(run, "read", "%04d" % int(part)), Path(run, "read", "%04d.part" % int(part))
    if out.exists():
        return
    shutil.rmtree(tmp, ignore_errors=True)  # an unfinished attempt at this part
    tmp.mkdir(parents=True)
    cuts = json.loads(Path(run, "cuts.json").read_text())
    writers = [pq.ParquetWriter(tmp / ("s%03d.parquet" % k), POSTINGS, compression="zstd", compression_level=1)
               for k in range(len(cuts) + 1)]
    info, held, rows, written, clock = [], [], 0, 0, Counter()
    mark = [time.monotonic()]

    def lap(name):
        now = time.monotonic()
        clock[name] += now - mark[0]
        mark[0] = now

    def flush():
        nonlocal held, rows, written
        if not held:
            return
        table = pa.concat_tables(held).combine_chunks().sort_by([("word", "ascending"), ("vol", "ascending")])
        word, edges = table["word"], [0]
        for cut in cuts:
            edges.append(bisect.bisect_left(range(len(table)), cut.encode(), key=lambda i: word[i].as_py().encode()))
        for writer, a, b in zip(writers, edges, edges[1:] + [len(table)]):
            if b > a:
                writer.write_table(table.slice(a, b - a))
        written += len(table)
        held, rows = [], 0
        lap("sort and write")

    todo = listed(run, int(part), int(parts))
    for vol, htid, year, catalogue in todo:
        path = find(htid)
        if path is None:
            info.append({"vol": vol, "status": "missing"})
            continue
        try:
            raw = path.read_bytes()
            lap("read")
            data = bz2.decompress(raw)
            lap("decompress")
            book = load(data)
            del data
            if book["htid"] != htid:
                raise ValueError("holds another volume")
            lap("parse")
            facts, total = count(book, year, catalogue)
            published = re.search(r"\d{4}", str(book["metadata"].get("pubDate") or ""))
            del book
            lap("count")
            table = rows_table(vol, total)
        except (OSError, ValueError, KeyError, EOFError) as e:
            info.append({"vol": vol, "status": "damaged", "error": repr(e)[:200]})
            continue
        held.append(table)
        rows += len(table)
        info.append(dict(facts, vol=vol, status="read", features_year=int(published.group()) if published else None,
                         distinct_words=len(table), words=sum(table["occurrences"].to_pylist()), file_bytes=len(raw)))
        lap("unpack")
        if rows >= RUN_ROWS:
            flush()
    flush()
    for writer in writers:
        writer.close()
    status = Counter(i["status"] for i in info)
    if status["missing"] + status["damaged"] > max(1, len(todo) // 1000):
        raise SystemExit("Too many volumes missing or damaged: %s. Nothing saved." % dict(status))
    pq.write_table(pa.Table.from_pylist(info, INFO), tmp / "info.parquet")
    if written != sum(i.get("distinct_words", 0) for i in info):
        raise ValueError("Rows were lost in writing")
    os.replace(tmp, out)
    print("part", part, dict(status), "rows", written, {k: round(v) for k, v in clock.items()}, "cpu", round(time.process_time()),
          "peak MB", resource.getrusage(resource.RUSAGE_SELF).ru_maxrss // 1024)


# When the rules in dates.py move a volume more than two years later, the text can overrule them. See notes/CORPUS_LANGUAGE_TRIALS.md.
# Either the first pages have the catalogue's year and not the new one, unless many other pages mention years in between, or the new year is much
# later and nothing in the text comes near it. A book's first pages say little about moves to an earlier year, which come from its label.
UNSUPPORTED = ("best_year - rights_year > 2 AND (front_catalogue > front_year AND NOT (between_year_pages >= 3 AND between_year_pages > 0.1 * year_pages) "
               "OR best_year - rights_year > 15 AND year_pages >= 5 AND near_year_pages = 0 AND between_year_pages < 0.05 * year_pages)")


def settle(run):
    """Join what reading found to the table of volumes. A new year that fits the text worse than the catalogue's gives way to it."""
    con = database()
    con.execute("CREATE TABLE info AS SELECT * FROM read_parquet('%s/read/[0-9][0-9][0-9][0-9]/info.parquet')" % run)
    rows, repeated = ask(con, "SELECT count(*), count(*) - count(DISTINCT vol) FROM info")[0]
    wanted = ask(con, "SELECT count(DISTINCT vol) FROM read_parquet('%s/list.parquet')" % run)[0][0]
    if rows != wanted or repeated:
        raise ValueError("Volumes %s of %s, repeated %s" % (rows, wanted, repeated))
    con.execute("CREATE TABLE settled AS SELECT v.*, l.weight, i.* EXCLUDE (vol), coalesce(%s, false) AS unsupported FROM "
                "read_parquet('volumes.parquet') v JOIN info i USING (vol) JOIN read_parquet('%s/list.parquet') l USING (vol)" % (
                    UNSUPPORTED.replace("best_year", "v.best_year").replace("rights_year", "v.rights_year"), run))
    con.execute("COPY (SELECT * EXCLUDE (unsupported) REPLACE (CASE WHEN unsupported THEN rights_year ELSE best_year END AS best_year, "
                "CASE WHEN unsupported THEN 'catalogue' ELSE date_source END AS date_source, "
                "CASE WHEN unsupported THEN 'low' ELSE date_confidence END AS date_confidence, "
                "CASE WHEN unsupported THEN date_source || ' year not supported by the text' ELSE date_flag END AS date_flag) FROM settled ORDER BY vol) "
                "TO '%s/volumes.part' (FORMAT parquet, COMPRESSION zstd)" % run)
    os.replace(run + "/volumes.part", run + "/volumes.parquet")
    print("volumes", rows, "new years withdrawn", ask(con, "SELECT count(*) FROM settled WHERE unsupported")[0][0])


def sort(run, stretch, parts):
    k = int(stretch)
    files.space()
    absent = [i for i in range(int(parts)) if not Path(run, "read", "%04d" % i, "s%03d.parquet" % k).exists()]
    if absent:
        raise SystemExit("Parts not read yet: %s" % absent[:20])
    out = Path(run, "postings", "%03d.parquet" % k)
    if out.exists():
        return
    for folder in ("postings", "words"):
        Path(run, folder).mkdir(exist_ok=True)
    con, began = database(), time.monotonic()
    source, part = "read_parquet('%s/read/[0-9][0-9][0-9][0-9]/s%03d.parquet')" % (run, k), "%s.part" % out
    con.execute("COPY (SELECT * FROM %s ORDER BY word, vol) TO '%s' (FORMAT parquet, COMPRESSION zstd, PARQUET_VERSION v2, "
                "ROW_GROUP_SIZE 122880)" % (source, part))
    before, after = (ask(con, "SELECT count(*), sum(occurrences), sum(vol::HUGEINT * match_pages) FROM " + s)[0]
                     for s in (source, "read_parquet('%s')" % part))
    if before != after:
        raise ValueError("Stretch %d: %s before sorting, %s after" % (k, before, after))
    con.execute("CREATE VIEW p AS SELECT * FROM read_parquet('%s')" % part)
    con.execute("CREATE TABLE many AS SELECT word FROM p GROUP BY word HAVING count(*) >= 5")
    con.execute("COPY (SELECT word, count(*) AS volumes, count(DISTINCT random_key) AS records, sum(match_pages)::BIGINT AS match_pages, "
                "sum(occurrences)::BIGINT AS occurrences, min(best_year) AS first_year, max(best_year) AS last_year FROM p SEMI JOIN many "
                "USING (word) JOIN read_parquet('%s/volumes.parquet') USING (vol) GROUP BY word ORDER BY word) "
                "TO '%s/words/%03d.parquet' (FORMAT parquet, COMPRESSION zstd)" % (run, run, k))
    Path(run, "postings", "%03d.json" % k).write_text(json.dumps({"rows": after[0], "words": int(after[1] or 0)}))
    os.replace(part, out)
    print("stretch", k, "rows", after[0], "MB", out.stat().st_size // 10**6, "seconds", round(time.monotonic() - began), "peak MB",
          resource.getrusage(resource.RUSAGE_SELF).ru_maxrss // 1024)


def finish(run):
    con, began = database(), time.monotonic()
    con.execute("CREATE VIEW volumes AS SELECT * FROM read_parquet('%s/volumes.parquet')" % run)
    rows, expected = ask(con, "SELECT count(*) FROM volumes")[0][0], ask(con, "SELECT sum(distinct_words), sum(words) FROM volumes")[0]
    done = [json.loads(p.with_suffix(".json").read_text()) for p in sorted(Path(run, "postings").glob("*.parquet"))]
    got = sum(d["rows"] for d in done), sum(d["words"] for d in done)
    if expected != got:
        raise ValueError("Rows and words expected %s, got %s" % (expected, got))
    copy = lambda sql, name: con.execute("COPY (%s) TO '%s/%s.parquet' (FORMAT parquet, COMPRESSION zstd)" % (sql, run, name))
    copy("SELECT best_year, serial_type, date_confidence, count(*) FILTER (status = 'read') AS volumes, "
         "count(DISTINCT bib) FILTER (status = 'read') AS records, sum({0})::BIGINT AS {0}, sum(usable_pages)::BIGINT "
         "AS usable_pages, sum(words)::BIGINT AS words, count(*) FILTER (status = 'missing') AS missing, count(*) FILTER (status = 'damaged') "
         "AS damaged FROM volumes GROUP BY ALL ORDER BY ALL".replace("{0}", PAGES), "totals")
    Path(run, "manifest.json").write_text(json.dumps({
        "built": time.strftime("%Y-%m-%d"), "features": "HTRC Extracted Features 2020.03", "catalogue": "hathi_full_20230101",
        "language": language.CODE, "tags": language.LANGUAGE.tags, "folded": language.FOLD if language.LANGUAGE.fold else None,
        "scripts": {p.name: hashlib.sha256(p.read_bytes()).hexdigest() for p in sorted(Path(__file__).parent.glob("*.py"))},
        "list": hashlib.sha256(Path(run, "list.parquet").read_bytes()).hexdigest(), "container": os.environ.get("APPTAINER_CONTAINER"),
        "packages": {m.__name__: m.__version__ for m in (duckdb, pa, orjson)},
        "rules": sys.modules["count"].__doc__, "status": dict(ask(con, "SELECT status, count(*) FROM volumes GROUP BY 1")),
        "rows": got[0], "words": int(got[1])}, indent=1))
    print("rows", got[0], "volumes", rows, "seconds", round(time.monotonic() - began))


if __name__ == "__main__":
    {f.__name__: f for f in (sample, strata, everything, stretches, read, settle, sort, finish)}[sys.argv[1]](*sys.argv[2:])
