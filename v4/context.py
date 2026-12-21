"""Stream exact term indicators and lexical presence. Never export raw text."""
import array
import bz2
import csv
import gzip
import json
import os
import random
import sys
import time
from contextlib import ExitStack
from pilot import extract

YEARS = [1860,1900,1920,1940,1970,1990]

def shard(year,s):
    t0 = time.monotonic()
    with open("v4/design.csv") as f:
        info = [r for r in csv.DictReader(f) if int(r["year"]) == year and r["role"]=="1"]
    terms = {r["term"]:i for i,r in enumerate(info)}
    rates = [min(1., 4.0*int(r["A"])/max(1,int(r["B"]))) for r in info]
    assert len(terms)==10
    with open("v4/context.tsv") as f:
        books = [r for r in csv.DictReader(f,delimiter="\t") if int(r["year"])==year and int(r["shard"])==s]
    assert books
    prefix = "checks/%s-%02d-" % (year,s)
    with ExitStack() as stack:
        out = [stack.enter_context(gzip.open(prefix+str(i)+".gz.part","wt",encoding="utf8",compresslevel=1)) for i in range(11)]
        for j,b in enumerate(books,1):
            key = b["htid"]
            rng = random.Random("v4-"+key)
            with bz2.open(extract.locate(key),"rt",encoding="utf8") as f:
                book = json.load(f)
            assert book["htid"]==key
            train = b["role"]=="1"
            for seq,yes,body in extract.pages(book):
                present = sorted(terms[w] for w in terms.keys() & set(map(str.lower,body)))
                # A simple random background pool independent of context membership.
                send = [10] if train and (yes or rng.random()<.08) else []
                for k in present:
                    if yes or not train or rng.random()<rates[k]:
                        send.append(k)
                if not send:
                    continue
                lex = sorted({w.lower() for w,tags in body.items() if len(w)>=2 and w.isalpha()
                              and w.lower()!="democracy" and any(t.startswith(("NN","VB","JJ")) and n>0 for t,n in tags.items())})
                mask = sum(1<<k for k in present)
                line = "%s\t%s\t%s\t%d\t%d\t%s\n" % (key,seq,b["role"],yes,mask," ".join(lex))
                for k in send:
                    out[k].write(line)
            if j%100==0 or j==len(books):
                print(year,s,j,len(books),round(time.process_time()/(time.monotonic()-t0),2),flush=True)
    for i in range(11):
        path = prefix+str(i)+".gz"
        os.replace(path+".part",path)

def pack(year,k):
    prefix = "checks/m-%d-%d" % (year,k)
    vocab = {}
    with open(prefix+".bin","wb") as data, open(prefix+".tsv","w") as rows:
        for s in range(32):
            with gzip.open("checks/%d-%02d-%d.gz"%(year,s,k),"rt",encoding="utf8") as f:
                for line in f:
                    fields,words = line.rstrip("\n").rsplit("\t",1)
                    ids = array.array("i",(vocab.setdefault(w,len(vocab)+1) for w in words.split()))
                    assert ids.itemsize==4 and sys.byteorder=="little"
                    data.write(ids.tobytes())
                    print(fields,len(ids),sep="\t",file=rows)
    with open(prefix+".vocab","w",encoding="utf8") as f:
        for word in sorted(vocab,key=vocab.get):
            print(word,file=f)
    print(year,k,len(vocab),flush=True)

if __name__=="__main__":
    mode,task,side = sys.argv[1],int(sys.argv[2]),int(sys.argv[3])
    if mode=="extract":
        shard(YEARS[task//16],2*(task%16)+side)
    elif mode=="pack":
        idx = 2*task+side
        # Pair similar-sized terms across two decades.
        pack(YEARS[idx%6],idx//6)
    else:
        raise ValueError(mode)
