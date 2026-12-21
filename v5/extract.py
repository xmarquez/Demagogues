import csv, os, gzip, sys, time
from pathlib import Path
from pilot import extract, matrix

def run(item,s):
    term,y=item.split("-")
    with open("design/"+item+"/draw.tsv") as f:
        rows=[r for r in csv.DictReader(f,delimiter="\t") if int(r["shard"])==s]
    assert rows
    base="results/%s/results/shard-%02d-%s"%(item,s,y)
    if os.path.isfile(base+".tsv") and os.path.isfile(base+".gz"):
        return
    start=time.monotonic()
    with open(base+".tsv.part","w") as counts,gzip.open(base+".gz.part","wt",encoding="utf8",compresslevel=1) as out:
        for r in rows:
            status,n,p,e=extract.extract(r,out,term)
            if status!="read":
                raise RuntimeError("Selected volume missing")
            print(r["htid"],n,p,e,sep="\t",file=counts)
    for ext in (".gz",".tsv"):
        os.replace(base+ext+".part",base+ext)
    print(item,s,len(rows),round(time.process_time()/(time.monotonic()-start),3),flush=True)

if __name__=="__main__":
    mode,wave,index,side=sys.argv[1:]
    index=int(index)
    side=int(side)
    batch=Path("state",wave)
    if mode=="extract":
        with (batch/"tasks.tsv").open() as f:
            task=list(csv.DictReader(f,delimiter="\t"))[index]
        run(task["item"],int(task["first"])+side)
    else:
        items=sorted((batch/"requested").read_text().split())
        if index*2+side<len(items):
            item=items[index*2+side]
            with open("design/"+item+"/plan.tsv") as f:
                count=int(next(csv.DictReader(f,delimiter="\t"))["shards"])
            os.chdir("results/"+item)
            if not Path("ready").exists():
                matrix.build(item.split("-")[1],count)
                Path("ready").touch()
