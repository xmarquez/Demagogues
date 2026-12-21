"""Cache-only extraction in paired, restartable shards."""
import csv
import gzip
import hashlib
import os
import resource
import sys
import time
from pathlib import Path
from pilot import extract


def run(index, side):
    with open("design/tasks.csv") as f:
        task = list(csv.DictReader(f))[index]
    year = int(task["year"])
    shard = int(task["first"]) + side
    table = Path("design/draw-%d.tsv" % year)
    with table.open() as f:
        rows = [r for r in csv.DictReader(f, delimiter="\t") if int(r["shard"]) == shard]
    assert rows and all(int(r["period"]) == year for r in rows)
    prefix = "results/shard-%02d-%d" % (shard,year)
    stamp = Path(prefix+".sha256")
    data = Path(prefix+".gz")
    audit = Path(prefix+".tsv")
    token = hashlib.sha256(table.read_bytes()+Path(extract.__file__).read_bytes()+
                           Path(__file__).read_bytes()).hexdigest()
    if stamp.exists():
        if stamp.read_text().strip()!=token or not data.is_file() or not audit.is_file():
            raise RuntimeError("Stale or incomplete inputs, use a fresh directory")
        return
    start = time.monotonic()
    with open(prefix+".tsv.part","w") as log, gzip.open(prefix+".gz.part","wt",compresslevel=1,encoding="utf-8") as out:
        for i,row in enumerate(rows,1):
            status,eligible,positive,emitted = extract.extract(row,out)
            if status!="read":
                raise RuntimeError("Missing EF "+row["htid"])
            print(row["htid"],eligible,positive,emitted,sep="\t",file=log)
            if i%100==0 or i==len(rows):
                print(year,shard,i,len(rows),round(time.process_time()/(time.monotonic()-start),3),
                      resource.getrusage(resource.RUSAGE_SELF).ru_maxrss,flush=True)
    os.replace(prefix+".gz.part",str(data))
    os.replace(prefix+".tsv.part",str(audit))
    stamp.write_text(token+"\n")


if __name__ == "__main__":
    run(int(sys.argv[1]),int(sys.argv[2]))
