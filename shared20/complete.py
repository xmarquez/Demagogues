"""Build a separate view containing only entire frozen frames. Never replace a book."""
import csv
from pathlib import Path
from v6.design import frames, save
from shared20.extend import rows, years, state

def prepare(root, recovered=False):
    missing = set() if recovered else {a["htid"] for a in rows(state / "missing.tsv")}
    fit, tasks, active = [], [], []
    for i, y in enumerate(years):
        path = Path("design") / str(y)
        members = list(rows(path / "members.tsv"))
        bad = {a["frame"] for a in members if a["htid"] in missing}
        if recovered:
            lost = {a["htid"] for a in rows(state / "missing.tsv")}
            keep = {a["frame"] for a in members if a["htid"] in lost}
        else:
            keep = set(frames) - bad
        if not keep:
            continue
        active.append(y)
        assert recovered or {"intersection","democracy"} <= keep
        selected = [a for a in members if a["frame"] in keep]
        assert len(selected) == 7820 * len(keep)
        ids = {a["htid"] for a in selected}
        draw = [a for a in rows(path / "draw.tsv") if a["htid"] in ids]
        assert len(draw) == len(ids) and ids.isdisjoint(missing)
        shards = {int(a["shard"]) for a in draw}
        assert len(shards)%2==0 and shards==set(range(len(shards)))
        out = root / path
        out.mkdir(parents=True)
        for name, table, names in [("draw",draw,"period htid bib role mask shard"),
                                   ("members",selected,"period frame draw role htid bib")]:
            save(out / (name+".tsv"), names, ([r[k] for k in names.split()] for r in table))
        for j,f in enumerate(frames):
            if f in keep:
                fit.extend((15*i+5*j+k, y, f, k+1) for k in range(5))
        tasks.extend((y,j) for j in range(0,len(shards),2))
        print(y,len(ids),len(shards),sorted(keep))
    assert len(fit)%2==0 and len(active)%2==0
    save(root / "state/tasks.tsv", "year first", tasks)
    save(root / "state/fit.tsv", "id year frame draw", fit)
    save(root / "state/years.tsv", "year", ((y,) for y in active))
    print(len(tasks),"extract",len(active)//2,"pack",len(fit)//2,"fit")

if __name__=="__main__":
    import sys
    assert sys.argv[1] in ("complete","recovered")
    prepare(Path(sys.argv[1]), sys.argv[1]=="recovered")
