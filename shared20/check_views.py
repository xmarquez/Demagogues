"""Verify exact membership, order and shard assignments after splitting work into two waves."""
import csv
from pathlib import Path

def table(path):
    with path.open() as f:
        return list(csv.DictReader(f,delimiter="\t"))

years = [y for y in range(1820,2020,10) if y not in [1830,1860,1900,1940,1970,2000]]
views = [Path("complete"),Path("recovered")]
ids = [int(row["id"]) for view in views for row in table(view/"state/fit.tsv")]
assert sorted(ids)==list(range(210))
total = 0
for y in years:
    d = Path("design")/str(y)
    members = table(d/"members.tsv")
    books = table(d/"draw.tsv")
    covered = set()
    for v in views:
        if not (v/d).exists():
            continue
        part = table(v/d/"members.tsv")
        frames = set(x["frame"] for x in part)
        assert covered.isdisjoint(frames)
        covered.update(frames)
        assert part == [x for x in members if x["frame"] in frames]
        used = set(x["htid"] for x in part)
        assert table(v/d/"draw.tsv") == [x for x in books if x["htid"] in used]
        total += len(part)
    assert covered == {"intersection","democracy","union"}
assert total == 7820*42
print("Verified",total,"memberships in 42 complete samples, 210 unique draws")
