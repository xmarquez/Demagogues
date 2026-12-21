"""Freeze new term-decade draws and rsync just their missing volumes, once."""
import csv, gzip, random, sys, os, tempfile, concurrent.futures as jobs
from collections import defaultdict
from pathlib import Path
from files import stub, download, publish, scratch, validate, space
from collect import log

TERMS=("liberty","freedom")
CAPS=(10,20,40,80,150,300,500,1000,1500,2000,3000)
def save(p,fields,rows):
    with open(str(p)+".part","w") as f:
        w=csv.writer(f,delimiter="\t",lineterminator="\n")
        w.writerow(fields.split())
        w.writerows(rows)
    os.replace(str(p)+".part",str(p))

def design(term):
    used=set()
    for f in Path("design").glob(term+"-*/draw.tsv"):
        with f.open() as r:
            keys={x["bib"] for x in csv.DictReader(r,delimiter="\t")}
            assert not keys.intersection(used)
            used.update(keys)
    for item in requested:
        if not item.startswith(term+"-"):
            continue
        year=int(item.split("-")[1])
        root=Path("design",item)
        if (root/"draw.tsv").exists():
            continue
        root.mkdir(exist_ok=True)
        hit={}
        with gzip.open("raw/"+item+".tsv.gz","rb") as f:
            for line in f:
                h,n=line.rstrip().split(b"\t")
                assert h not in hit and int(n)>0
                hit[h]=int(n)
        groups=defaultdict(list)
        with open("state/%d.tsv"%year,"rb") as f, gzip.open("lists/"+item+".tsv.gz","wb") as dest:
            for line in f:
                h,b=line.rstrip(b"\n").split(b"\t")
                if h in hit:
                    dest.write(h+b"\t"+str(hit[h]).encode()+b"\n")
                    if b:
                        groups[b.decode()].append(h.decode())
        nvol=sum(map(len,groups.values()))
        keys=sorted(set(groups)-used)
        n=len(keys)
        nt=min(200,max(1,n//5))
        nc=min(120,max(1,n*12//100))
        cap=max(k for k in CAPS if k*5<=(n-nt-nc)*4)
        rng=random.Random("concept-20261221-"+item)
        rng.shuffle(keys)
        rows={}
        members=[]
        for j,key in enumerate(keys[:nt+nc]):
            rows[rng.choice(groups[key])]=(key,"test" if j<nt else "calibrate")
        pool=keys[nt+nc:]
        for i in range(1,6):
            for j,key in enumerate(rng.sample(pool,cap),1):
                h=rng.choice(groups[key])
                rows[h]=(key,"train")
                members.append((year,h,key,i,j))
        used.update(b for b,role in rows.values())
        shards=2*((len(rows)+999)//1000)
        save(root/"members.tsv","period htid bib rep position",members)
        save(root/"plan.tsv","term year raw eligible keys available cap calibrate test train shards",
             [(term,year,len(hit),nvol,len(groups),n,cap,nc,nt,len(rows)-nt-nc,shards)])
        ordered=sorted(rows)
        rng.shuffle(ordered)
        save(root/"draw.tsv","period htid bib role shard",
             [(year,h,*rows[h],i%shards) for i,h in enumerate(ordered)])
        log("draw",item,nvol,n,cap,len(rows))

def check(h):
    for alt in (False,True):
        p=Path("cache")/stub(h,alt)
        if p.is_file() and p.stat().st_size>0:
            return True
    return False

def sync(missing,batch):
    # One rsync stream. Overlap the next batch with integrity checks on this one.
    if not missing:
        return
    def stage(block):
        space()
        td=tempfile.TemporaryDirectory(dir=scratch(),prefix="lf-")
        download(block,Path(td.name))
        return td
    with open(batch/"added.tsv","a") as record, jobs.ThreadPoolExecutor(2) as workers, jobs.ThreadPoolExecutor(1) as io:
        fetch=io.submit(stage,missing[:1536])
        for i in range(0,len(missing),1536):
            block=missing[i:i+1536]
            with fetch.result() as td:
                if i+1536<len(missing):
                    fetch=io.submit(stage,missing[i+1536:i+3072])
                def one(h):
                    p=Path(td)/stub(h)
                    digest=validate(p,h)
                    publish(p,h)
                    return h,p.stat().st_size,digest
                for row in workers.map(one,block):
                    print(*row,sep="\t",file=record)
                record.flush()
                log("synced",i+len(block),len(missing))

if __name__=="__main__":
    assert Path("state/indexed").exists()
    batch=Path("state",sys.argv[1])
    requested=sorted((batch/"requested").read_text().split())
    assert len(set(requested))==len(requested)>0
    assert all(k in {t+"-"+str(y) for t in TERMS for y in range(1700,2020,10)} for k in requested)
    with jobs.ProcessPoolExecutor(2) as pool:
        list(pool.map(design,TERMS))
    ids=set()
    tasks=[]
    for item in requested:
        with open("design/"+item+"/draw.tsv") as f:
            rows=list(csv.DictReader(f,delimiter="\t"))
        ids.update(r["htid"] for r in rows)
        tasks.extend((item,k) for k in range(0,max(int(r["shard"]) for r in rows)+1,2))
    with jobs.ThreadPoolExecutor(4) as workers:
        missing=[]
        hs=sorted(ids)
        for i in range(0,len(hs),2000):
            b=hs[i:i+2000]
            missing.extend(h for h,ok in zip(b,workers.map(check,b)) if not ok)
    log("selected",len(ids),"missing",len(missing))
    # Preserve the original transfer set across retries, even if publication
    # completed for part of a batch before a worker was interrupted.
    manifest=batch/"missing.tsv"
    if not manifest.exists():
        save(manifest,"htid",((h,) for h in missing))
    sync(missing,batch)
    assert all(check(h) for h in missing)
    save(batch/"tasks.tsv","item first",tasks)
    log("ready",len(tasks))
