"""Reconstruct each group's private transfer ledger from the additive cache and UTC logs.

Only use on the original scratch cache. publish() copies to a newly created file
before linking, so its mtime records local publication, not the remote rsync date.
The input cache, original combined log and all model files are read-only here.
"""
import csv, hashlib, os, re, sys
from pathlib import Path
from datetime import datetime, timezone
from concurrent.futures import ThreadPoolExecutor
from files import stub

def timestamp(line):
    return datetime.strptime(line.split()[0],"%Y-%m-%dT%H:%M:%SZ").replace(tzinfo=timezone.utc).timestamp()

def rebuild(group):
    batch=Path("state",group)
    job=(batch/"jobs").read_text().splitlines()[0].split()[1]
    log,=Path("logs").glob("lf-design-"+job+"_*.log")
    lines=log.read_text().splitlines()
    start,=[s for s in lines if " selected " in s and " missing " in s]
    end,=[s for s in lines if " ready " in s]
    count,missing=map(int,re.findall(r"\d+",start.split(" selected ")[1]))
    first,last=timestamp(start)-2,timestamp(end)+2
    selected=set()
    for item in (batch/"requested").read_text().split():
        with open("design/"+item+"/draw.tsv") as f:
            selected.update(r["htid"] for r in csv.DictReader(f,delimiter="\t"))
    assert len(selected)==count

    def inspect(h):
        p=Path("cache",stub(h))
        if not p.is_file():
            p=Path("cache",stub(h,True))
        st=p.stat()
        assert st.st_size>0
        if first<=st.st_mtime<=last:
            digest=hashlib.sha256()
            with p.open("rb") as f:
                for block in iter(lambda:f.read(1024**2),b""):
                    digest.update(block)
            return h,st.st_size,digest.hexdigest()

    rows=[]
    keys=sorted(selected)
    with ThreadPoolExecutor(4) as pool:
        for i in range(0,count,2048):
            rows.extend(r for r in pool.map(inspect,keys[i:i+2048]) if r)
    print(group,count,missing,len(rows),sum(r[1] for r in rows),flush=True)
    assert len(rows)==missing
    dest=batch/"reconciled.tsv"
    tmp=dest.with_suffix(".part")
    with tmp.open("w") as f:
        for row in rows:
            print(*row,sep="\t",file=f)
    os.replace(tmp,dest)

def verify():
    rows={}
    for group in "bcdef":
        with open("state/"+group+"/reconciled.tsv") as f:
            for line in f:
                h,n,d=line.rstrip().split("\t")
                assert h not in rows
                rows[h]=(n,d)
    matched=set()
    incomplete=0
    with open("state/added.tsv") as f:
        for line in f:
            fields=line.rstrip().split("\t")
            if len(fields)!=3 or fields[0] not in rows or len(fields[2])!=64:
                incomplete+=1
                continue
            h,n,d=fields
            if rows[h]!=(n,d):
                incomplete+=1
                continue
            matched.add(h)
    print("transfers",len(rows),"bytes",sum(int(n) for n,d in rows.values()),
          "original matching",len(matched),"fragmented",incomplete,"recovered",len(rows)-len(matched))
    assert len(rows)==148730

if __name__=="__main__":
    arg=sys.argv[1]
    if arg=="verify":
        verify()
    else:
        assert arg in ("bcd","e","f")
        for group in arg:
            rebuild(group)
