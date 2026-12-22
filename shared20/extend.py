"""Reuse the frozen v6 selector and page reader, reserving all pilot records first."""
import csv
import sys
from concurrent.futures import ThreadPoolExecutor
from pathlib import Path
from v6 import design as v6, pages

years = [y for y in range(1820, 2020, 10) if y not in v6.years]
state = Path("state")


def rows(path):
    with path.open() as stream:
        yield from csv.DictReader(stream, delimiter="\t")


def design():
    used = set()
    for y in v6.years:
        used.update(r["bib"] for r in rows(Path("pilot/design") / str(y) / "draw.tsv"))
    assert len(used) == 79429 and len(years) == 14
    ids, tasks, overlap, pools = set(), [], [], []
    for y in years:
        before = used.copy()
        selected, task, counts, plan = v6.select(y, used)
        assert ids.isdisjoint(selected)
        ids.update(selected)
        records = {r["bib"] for r in rows(Path("design") / str(y) / "draw.tsv")}
        assert before.isdisjoint(records) and used == before | records
        tasks.extend(task)
        overlap.extend(counts)
        pools.extend(plan)
    v6.save(state / "overlap.tsv", "year mask volumes with_bib", overlap)
    v6.save(state / "pools.tsv", "year frame train calibrate test", pools)
    keys = sorted(ids)
    missing = []
    with ThreadPoolExecutor(4) as pool:
        for i in range(0, len(keys), 2048):
            batch = keys[i:i + 2048]
            missing.extend(h for h, ok in zip(batch, pool.map(v6.check, batch)) if not ok)
    print("selected", len(keys), "missing", len(missing), flush=True)
    if not (state / "missing.tsv").exists():
        v6.save(state / "missing.tsv", "htid", ((h,) for h in missing))
    v6.sync(missing, state)
    assert all(v6.check(h) for h in missing)
    v6.save(state / "tasks.tsv", "year first", tasks)
    print("ready", len(tasks))


if __name__ == "__main__":
    if sys.argv[1] == "design":
        design()
    else:
        stage, index, side = sys.argv[1:]
        if stage == "extract":
            t = list(rows(state / "tasks.tsv"))[int(index)]
            pages.shard(t["year"], int(t["first"]) + int(side))
        else:
            assert stage == "pack"
            pages.pack(years[2 * int(index) + int(side)])
