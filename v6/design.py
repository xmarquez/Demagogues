"""Shared workset draws, frozen before any file availability checks."""
from pathlib import Path
from collections import defaultdict, Counter
import concurrent.futures as jobs
import gzip, random
from v5.design import check, save, sync
from collect import log

years=(1830,1860,1900,1940,1970,2000)
terms=("democracy","liberty","freedom")
frames=("union","intersection","democracy")
quotas={"train":1500,"calibrate":120,"test":200}

def frame_ok(mask,frame):
    return frame=="union" or (frame=="intersection" and mask==7) or (frame=="democracy" and mask&1)

def select(y,used):
    flags=Counter()
    for j,t in enumerate(terms):
        path=Path("old" if j else "source","lists","%s-%s.tsv.gz"%(t,y))
        with gzip.open(str(path),"rt") as f:
            for row in f:
                h,n=row.rstrip().split("\t")
                assert int(n)>0 and not flags[h] & (1<<j)
                flags[h]|=1<<j
    groups=defaultdict(list)
    matched=set()
    with open("old/state/%s.tsv"%y) as f:
        for line in f:
            h,b=line.rstrip("\n").split("\t")
            if h in flags:
                assert h not in matched
                matched.add(h)
                if b:
                    groups[b].append(h)
    assert len(matched)==len(flags)
    catalog=Counter(flags[h] for hs in groups.values() for h in hs)
    raw=Counter(flags.values())
    keys=sorted(set(groups)-used)
    rng=random.Random("shared-v6-"+str(y))
    rng.shuffle(keys)
    n=len(keys)
    role={b:("test" if i<n//10 else "calibrate" if i<7*n//40 else "train") for i,b in enumerate(keys)}
    choices={f:{r:[] for r in quotas} for f in frames}
    for b in keys:
        for frame in frames:
            if any(frame_ok(flags[h],frame) for h in groups[b]):
                choices[frame][role[b]].append(b)
    plans=[]
    for f in frames:
        counts=[len(choices[f][r]) for r in quotas]
        log(y,f,counts)
        plans.append((y,f,*counts))
        assert all(len(choices[f][r])>=quotas[r] for r in quotas)
    selected={}
    members=[]
    for rep in range(6):
        order=keys[:]
        rng.shuffle(order)
        for b in order:
            if len(groups[b])>1:
                rng.shuffle(groups[b])
        for f in frames:
            for r,k in quotas.items():
                if (rep==0)!=(r!="train"):
                    continue
                candidates=set(choices[f][r])
                i=0
                for b in order:
                    if b not in candidates:
                        continue
                    h=next(h for h in groups[b] if frame_ok(flags[h],f))
                    selected[h]=(b,r,flags[h])
                    members.append((y,f,rep,r,h,b))
                    i+=1
                    if i==k:
                        break
                assert i==k
    used.update(b for b,r,m in selected.values())
    path=Path("design",str(y))
    path.mkdir(exist_ok=True)
    shards=2*((len(selected)+899)//900)
    ids=sorted(selected)
    rng.shuffle(ids)
    save(path/"draw.tsv","period htid bib role mask shard",[(y,h,*selected[h],i%shards) for i,h in enumerate(ids)])
    save(path/"members.tsv","period frame draw role htid bib",members)
    log("selected",y,len(ids),shards)
    return ids,[(y,j) for j in range(0,shards,2)],[(y,k,raw[k],catalog[k]) for k in range(1,8)],plans

if __name__=="__main__":
    state=Path("state")
    ids=set()
    used=set()
    tasks=[]
    overlap=[]
    plans=[]
    for year in years:
        h,t,o,p=select(year,used)
        assert ids.isdisjoint(h)
        ids.update(h)
        tasks.extend(t)
        overlap.extend(o)
        plans.extend(p)
    save(state/"overlap.tsv","year mask volumes with_bib",overlap)
    save(state/"pools.tsv","year frame train calibrate test",plans)
    missing=[]
    keys=sorted(ids)
    with jobs.ThreadPoolExecutor(4) as pool:
        for i in range(0,len(keys),2048):
            a=keys[i:i+2048]
            missing.extend(h for h,ok in zip(a,pool.map(check,a)) if not ok)
    log("selected",len(ids),"missing",len(missing))
    if not (state/"missing.tsv").exists():
        save(state/"missing.tsv","htid",((h,) for h in missing))
    sync(missing,state)
    assert all(check(h) for h in missing)
    save(state/"tasks.tsv","year first",tasks)
    log("ready",len(tasks))
