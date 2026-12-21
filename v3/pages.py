"""Reserve independent evaluation books and census all eligible v2 pages for 3B."""
import bz2, csv, gzip, json, os, sys, time
from pathlib import Path
from pilot import extract, matrix

YEARS = [1860, 1900, 1920, 1940, 1970, 1990]

def rows(path):
    with open(path) as f:
        return list(csv.DictReader(f, delimiter="\t"))

def fresh(year, side):
    books = [r for r in rows("reserve.tsv") if int(r["period"]) == year]
    assert len(books) == 200
    for s in (side, side+2):
        path = "results/shard-%02d-%d.gz" % (s, year)
        with gzip.open(path+".part","wt",compresslevel=1,encoding="utf-8") as out:
            for b in books:
                if int(b["shard"]) == s:
                    status, n, p, m = extract.extract(b, out)
                    if status != "read":
                        raise RuntimeError("Missing reserve " + b["htid"])
                    print(b["htid"],n,p,m)
        os.replace(path+".part",path)

def census(year, shard):
    with open("v3/terms.csv") as f:
        terms = [x["term"] for x in csv.DictReader(f)]
    assert len(terms)==len(set(terms))==30
    index = {t:i for i,t in enumerate(terms)}
    books = rows("frozen/design/draw-%s.tsv" % year)[shard::24]
    path = "checks/%s-%02d.tsv" % (year,shard)
    t0 = time.monotonic()
    with open(path+".part","w") as log:
        for i,b in enumerate(books):
            with bz2.open(extract.locate(b["htid"]),"rt",encoding="utf-8") as f:
                book = json.load(f)
            assert book["htid"] == b["htid"]
            hits = [[0]*len(terms), [0]*len(terms)]
            total = [0,0]
            for seq,yes,body in extract.pages(book):
                total[yes] += 1
                for w in set(map(str.lower,body)).intersection(index):
                    hits[yes][index[w]] += 1
            print(b["htid"],b["bib"],b["role"],*total,*hits[0],*hits[1],sep="\t",file=log)
            if (i+1)%100==0 or i+1==len(books):
                print(year,shard,i+1,len(books),round(time.process_time()/(time.monotonic()-t0),3),flush=True)
    os.replace(path+".part",path)

if __name__ == "__main__":
    mode, task, side = sys.argv[1], int(sys.argv[2]), int(sys.argv[3])
    if mode == "census":
        census(YEARS[task//12],2*(task%12)+side)
    elif mode == "fresh":
        fresh(YEARS[task],side)
    elif mode == "matrix":
        matrix.build(YEARS[task*2+side],4)
    else:
        raise ValueError(mode)
