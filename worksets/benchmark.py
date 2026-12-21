"""Benchmark the actual transfer and validation path on eligible 1830s IDs."""
import gzip
import json
import time
import tempfile
from pathlib import Path
from files import CACHE, space, download, publish, validate, stub, scratch
from reconcile import lines
from collect import log

if __name__=="__main__":
    if not Path("state/checked").exists():
        raise RuntimeError("Reproduce July before syncing")
    ok = lines("state/1830.ids")
    new = set()
    for term in ("democratic","equality","suffrage"):
        with gzip.open("raw/"+term+"-1830.tsv.gz","rb") as f:
            new.update(r.split(b"\t")[0] for r in f)
    eligible = sorted(h.decode() for h in new.intersection(ok))
    wanted = []
    for h in eligible[::max(1,len(eligible)//1024)]:
        if not any((CACHE/stub(h,old)).exists() for old in (False,True)) and not (Path("prior/topup")/stub(h)).exists():
            wanted.append(h)
        if len(wanted)==384:
            break
    free=space()
    start=time.monotonic()
    with tempfile.TemporaryDirectory(dir=scratch()) as tmp:
        root=Path(tmp)
        log("eligible",len(eligible),"probe",len(wanted),"free",free)
        download(wanted,root)
        log("transfer seconds",time.monotonic()-start)
        size=0
        with open("state/bench.tsv","x") as out:
            for h in wanted:
                src=root/stub(h)
                sha=validate(src,h)
                if publish(src,h):
                    size+=src.stat().st_size
                    print(h,src.stat().st_size,sha,sep="\t",file=out)
        log("synced bytes",size,"seconds",time.monotonic()-start)
