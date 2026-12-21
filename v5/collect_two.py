"""Recover complete Solr slices in a new directory. Keep the source run immutable."""
import concurrent.futures
import gzip
import os
import subprocess
import time
from pathlib import Path
from collect import url, parse, log, YEARS
from catalog import period

def index():
    if Path("state/indexed").exists():
        return
    out = {y:open("state/%s.tsv.part"%y,"wb") for y in YEARS}
    with gzip.open("source/prior/snapshot/archive/hathi_full_20230101.txt.gz","rb") as f:
        for row in f:
            fields = row.split(b"\t",19)
            year = period(fields)
            if year:
                out[year].write(fields[0]+b"\t"+fields[3].strip()+b"\n")
    for y,h in out.items():
        h.close()
        os.replace(h.name,"state/%s.tsv"%y)
    Path("state/indexed").touch()
    log("catalogue indexed")

def recover(term,y,start,end,level=0):
    # Split the publication-date OR into disjoint shorter ranges after server errors.
    part = Path("raw/%s-%s-%s.json.part"%(term,start,end))
    years = lambda a,b:" OR ".join("(volumepubDate_txt:%d)"%i for i in range(a,b))
    from urllib.parse import quote
    enc = lambda a,b:quote(years(a,b),safe=":/(),=*")
    endpoint = url(term,y).replace(enc(y,y+10),enc(start,end))
    assert enc(start,end) in endpoint
    r = subprocess.run(["curl","-fsS","--connect-timeout","20","--max-time","1200",
                        "--speed-limit","50","--speed-time","180","--max-filesize","268435456",
                        "-o",str(part),endpoint])
    if r.returncode and r.returncode not in (18,28,56):
        raise RuntimeError("curl status %d"%r.returncode)
    try:
        if r.returncode:
            raise ValueError("connection interrupted")
        values = parse(part)
        if not values:
            raise ValueError("empty slice")
        return values
    except (ValueError,KeyError,TypeError):
        if level>=2:
            raise
        mid=(start+end)//2
        log("retry by year range",term,start,mid,end)
        time.sleep(3)
        a=recover(term,y,start,mid,level+1)
        b=recover(term,y,mid,end,level+1)
        if not a.keys().isdisjoint(b):
            raise ValueError("repeated volume across years")
        a.update(b)
        return a

def run():
    missing = []
    for y in YEARS:
        for term in ("liberty","freedom"):
            dest=Path("raw/%s-%d.tsv.gz"%(term,y))
            original=Path("source")/dest
            if not dest.exists() and original.exists():
                os.link(str(original),str(dest))
            if not dest.exists():
                missing.append((y,term,dest))
    log("pending",len(missing))
    failures=0
    for y,term,dest in missing:
        try:
            items=recover(term,y,y,y+10)
            tmp=str(dest)+".part"
            with gzip.open(tmp,"wt",compresslevel=3) as f:
                for h in sorted(items):
                    print(h,items[h],sep="\t",file=f)
            os.replace(tmp,str(dest))
            failures=0
            log("recovered",term,y,len(items))
        except (RuntimeError,ValueError,KeyError,OSError) as e:
            failures+=1
            log("failed",term,y,str(e)[:180])
            if failures>=3:
                break
            time.sleep(30)
    if any(not p.exists() for _,_,p in missing):
        raise RuntimeError("Some exports still unavailable")

if __name__=="__main__":
    with concurrent.futures.ThreadPoolExecutor(1) as bg:
        job=bg.submit(index)
        try:
            run()
        finally:
            job.result()
