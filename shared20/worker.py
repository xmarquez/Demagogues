import sys
from pathlib import Path
from v6 import pages
from shared20.extend import rows

stage,index,side = sys.argv[1:]
if stage=="extract":
    t = list(rows(Path("state/tasks.tsv")))[int(index)]
    pages.shard(t["year"], int(t["first"])+int(side))
else:
    assert stage=="pack"
    years = [int(t["year"]) for t in rows(Path("state/years.tsv"))]
    pages.pack(years[2*int(index)+int(side)])
