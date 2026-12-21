"""Cross-term, checkpointed EF 2.0 sync. Run only inside the Slurm allocation."""
import concurrent.futures as futures
import csv
import fcntl
import gzip
import hashlib
import os
from pathlib import Path
import shutil
import subprocess
import tempfile
import time

from collect import TERMS, ORDER, YEARS, fetch, log
from files import CACHE, SUFFIX, download, publish, scratch, space, stub, validate
from reconcile import lines

def initial_inventory():
    with gzip.open("prior/snapshot/local.paths.gz","rb") as src:
        ids={r.rstrip().split(b"/")[-1][:-len(SUFFIX)].translate(bytes.maketrans(b"+=,",b":/.")) for r in src}
    if len(ids)!=1561719:
        raise ValueError("Unexpected prior inventory")
    # stage() also checks current paths, allowing a restart even if the last
    # batch published files just before interruption. Re-scan at completion.
    return ids

def inventory():
    # Include the normal tree and old dotted Michigan filenames. One directory
    # walk per launch, plus a fresh one for the final independent audit.
    available = set()
    p = subprocess.Popen(["find",str(CACHE.resolve()),"-type","f","-name","*.json.bz2",
                          "-size","+0c","-printf","%f\\n"],stdout=subprocess.PIPE)
    for name in p.stdout:
        htid = name.rstrip()[:-len(SUFFIX)].translate(bytes.maketrans(b"+=,",b":/."))
        available.add(htid)
    if p.wait():
        raise RuntimeError("Could not inventory cache")
    return available

def prepare(term,year,eligible,release):
    name = "%s-%d"%(term,year)
    out = Path("lists",name+".tsv.gz")
    tmp = str(out)+".part"
    count = 0
    ids = set()
    absent = []
    with gzip.open("raw/"+out.name,"rb") as src, gzip.open(tmp,"wb",compresslevel=3) as dst:
        for line in src:
            h,n = line.rstrip().split(b"\t")
            count += 1
            if h not in eligible:
                continue
            if h in ids or int(n)<=0:
                raise ValueError("Duplicate or invalid record in "+name)
            ids.add(h)
            if stub(h.decode()).encode() not in release:
                absent.append(h)
            dst.write(line)
    os.replace(tmp,str(out))
    for h in absent:
        ids.remove(h)
    Path("lists",name+".unavailable").write_bytes(b"".join(h+b"\n" for h in absent))
    return count,ids,absent

def check_and_add(item):
    h,src = item
    try:
        digest = validate(src,h)
        n = src.stat().st_size
        added = publish(src,h)
        return h,n,digest,added
    except (ValueError,OSError,EOFError) as e:
        log("Validation or publication error",h,repr(e))
        raise

def stage(batch):
    space()
    td = tempfile.TemporaryDirectory(dir=scratch(),prefix="ht-")
    folder = Path(td.name)
    items = []
    wanted = []
    for h in batch:
        dest = CACHE/stub(h)
        alt = CACHE/stub(h,True)
        if dest.exists() or (alt!=dest and alt.exists()):
            # An interrupted job may have published files since its checkpoint.
            continue
        saved = Path("prior/topup")/stub(h)
        if h.encode() in SUPPLEMENT and saved.exists():
            items.append((h,saved))
        else:
            wanted.append(h)
            items.append((h,folder/stub(h)))
    if wanted:
        download(wanted,folder)
    return td,items

def sync_batch(ids,available,progress,ledger):
    if not ids:
        return
    # At most one external rsync in flight, and one staged batch queued.
    blocks = [ids[i:i+1536] for i in range(0,len(ids),1536)]
    with futures.ThreadPoolExecutor(1) as io, futures.ThreadPoolExecutor(2) as cpu:
        task = io.submit(stage,blocks[0])
        for i,block in enumerate(blocks):
            td,items = task.result()
            if i+1<len(blocks):
                task = io.submit(stage,blocks[i+1])
            try:
                for h,n,digest,added in cpu.map(check_and_add,items):
                    if added:
                        progress[0]+=1
                        progress[1]+=n
                        print(h,n,digest,sep="\t",file=ledger)
                ledger.flush()
                available.update(h.encode() for h in block)
                log("batch",i+1,len(blocks),"verified",len(items),"added",*progress,"free",space())
            finally:
                td.cleanup()

def status(stats,available,progress,stage_name):
    path = Path("state/progress.tsv")
    tmp = path.with_suffix(".part")
    with tmp.open("w") as f:
        print("term","period","raw","eligible","outside_release","in_cache","missing",sep="\t",file=f)
        for (term,y),row in sorted(stats.items()):
            print(term,y,*row,sep="\t",file=f)
    os.replace(str(tmp),str(path))
    log(stage_name,"slices",len(stats),"inventory",len(available),"added",*progress)

def audit():
    # Rebuild coverage from files physically present, independent of the ledger.
    actual = inventory()
    union = set()
    rows = {}
    for term in TERMS:
        for y in YEARS:
            stem = "%s-%d"%(term,y)
            with gzip.open("lists/"+stem+".tsv.gz","rb") as f:
                ids = {r.split(b"\t")[0] for r in f}
            missing = ids-actual
            union.update(ids)
            with gzip.open("raw/"+stem+".tsv.gz","rb") as f:
                n = sum(1 for _ in f)
            absent = lines("lists/"+stem+".unavailable")
            rows[term,y]=[n,len(ids),len(absent),len(ids)-len(missing),len(missing)]
    status(rows,actual,[0,0],"audit")
    missing=union-actual
    Path("state/not_cached.ids").write_bytes(b"".join(h+b"\n" for h in sorted(missing)))
    log("final audit",len(union),"unique eligible",len(missing),"missing")
    if missing:
        raise RuntimeError("Audit found missing volumes")
    Path("state/COMPLETE").write_text(str(len(union))+"\n")

def main():
    global SUPPLEMENT
    if not Path("state/checked").exists() or not CACHE.is_dir():
        raise RuntimeError("Run and check catalogue indexing first")
    if Path("state/COMPLETE").exists():
        raise RuntimeError("Already complete")
    SUPPLEMENT=lines("prior/results/missing-cache.txt")
    stats={}
    progress=[0,0]
    space()
    with futures.ThreadPoolExecutor(2) as bg, open("state/added.tsv","a") as ledger:
        collector=bg.submit(fetch,ORDER)
        scan=bg.submit(initial_inventory)
        release=lines("prior/snapshot/2020.03.file_listing.txt")
        if len(release)<17000000:
            raise ValueError("Incomplete EF 2.0 manifest")
        available=scan.result()
        log("inventory loaded",len(available),"manifest",len(release))
        if len(available)<1561719:
            raise ValueError("Unexpected cache inventory")
        last=None
        while True:
            done=collector.done()
            ready=[(term,y) for y in ORDER for term in TERMS
                   if (term,y) not in stats and Path("raw","%s-%d.tsv.gz"%(term,y)).exists()]
            if not ready:
                if done:
                    break
                time.sleep(12)
                continue
            for term,y in ready:
                if last!=y:
                    eligible=lines("state/%d.ids"%y)
                    last=y
                count,ids,absent=prepare(term,y,eligible,release)
                missing=ids-available
                log("slice",term,y,"eligible",len(ids)+len(absent),"needed",len(missing),"absent",len(absent))
                try:
                    sync_batch(sorted(h.decode() for h in missing),available,progress,ledger)
                except Exception as exc:
                    log("SYNC PAUSED; finishing the ID exports",repr(exc))
                    Path("state/SYNC_PAUSED").write_text(repr(exc)+"\n")
                    raise
                stats[term,y]=[count,len(ids)+len(absent),len(absent),len(ids),len(absent)]
                status(stats,available,progress,"progress")
        collector.result()
    if len(stats)!=len(TERMS)*len(YEARS):
        raise RuntimeError("Incomplete workset coverage")
    del release,available
    audit()

if __name__=="__main__":
    with open("state/run.lock","a") as mutex:
        fcntl.flock(mutex,fcntl.LOCK_EX|fcntl.LOCK_NB)
        main()
