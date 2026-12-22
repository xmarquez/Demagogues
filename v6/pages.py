"""One pass over shared volumes. The mask bits are noun labels, independent of retrieval."""
import array, bz2, csv, json, os, random, sys
from pathlib import Path
from pilot.extract import features, locate, TAGS
from v6.design import years,terms,save
from collect import log

def pages(book):
    rng=random.Random("shared-background-"+book["htid"])
    for p in book["features"]["pages"]:
        if p.get("calculatedLanguage")!="en" or int(p.get("sentenceCount") or 0)<3:
            continue
        body=(p.get("body") or {}).get("tokenPosCount") or {}
        mask=0
        for w,tags in body.items():
            if w.lower() in terms and any(tags.get(k,0)>0 for k in TAGS):
                mask|=1<<terms.index(w.lower())
        yield p["seq"],mask,body,rng.randrange(16)==0

def shard(y,j):
    base="checks/%s-%02d"%(y,j)
    if Path(base+".ok").exists():
        return
    words={}
    audit=[]
    with open("design/%s/draw.tsv"%y) as f,open(base+".bin","wb") as out,open(base+".tsv","w") as meta:
        for a in csv.DictReader(f,delimiter="\t"):
            if int(a["shard"])!=j:
                continue
            h=a["htid"]
            with bz2.open(locate(h),"rt",encoding="utf8") as stream:
                book=json.load(stream)
            assert book["htid"]==h
            eligible=kept=positives=0
            for seq,mask,body,sample in pages(book):
                eligible+=1
                positives+=int(mask>0)
                if a["role"]=="train" and not mask and not sample:
                    continue
                # Keep even empty rows so all outcomes and exclusion rules share a denominator.
                data=array.array("i")
                for token in features(body,target="").split():
                    w,n=token.rsplit(":",1)
                    data.extend((words.setdefault(w,len(words)+1),int(n)))
                assert data.itemsize==4
                if sys.byteorder!="little":
                    data.byteswap()
                out.write(data.tobytes())
                print(h,seq,mask,len(data)//2,sep="\t",file=meta)
                kept+=1
            audit.append((h,eligible,positives,kept))
    assert audit
    save(Path(base+".audit"),"htid eligible positives kept",audit)
    with open(base+".vocab","w",encoding="utf8") as f:
        for word in sorted(words,key=words.get):
            print(word,file=f)
    Path(base+".ok").touch()
    log(y,j,len(audit),sum(row[3] for row in audit))

def pack(y):
    with open("design/%s/draw.tsv"%y) as f:
        draw={a["htid"]:a for a in csv.DictReader(f,delimiter="\t")}
    words={}
    seen=set()
    with open("checks/%s.tsv"%y,"w") as rows:
        print("htid","seq","mask","size","shard",sep="\t",file=rows)
        for j in range(max(int(a["shard"]) for a in draw.values())+1):
            base="checks/%s-%02d"%(y,j)
            assert Path(base+".ok").exists()
            with open(base+".vocab",encoding="utf8") as f,open(base+".map","wb") as out:
                data=array.array("i")
                for line in f:
                    data.append(words.setdefault(line.strip(),len(words)+1))
                if sys.byteorder!="little":
                    data.byteswap()
                out.write(data.tobytes())
            with open(base+".audit") as f:
                counts={}
                for a in csv.DictReader(f,delimiter="\t"):
                    h=a["htid"]
                    assert h not in seen and int(draw[h]["shard"])==j
                    seen.add(h)
                    counts[h]=[int(a["kept"]),int(a["positives"])]
                    assert int(a["kept"])<=int(a["eligible"])
                    if draw[h]["role"]!="train":
                        assert a["kept"]==a["eligible"]
            size=0
            with open(base+".tsv") as f:
                for line in f:
                    h,seq,mask,n=line.rstrip().split("\t")
                    assert 0<=int(mask)<=7
                    counts[h][0]-=1
                    counts[h][1]-=int(mask!="0")
                    size+=int(n)
                    print(h,seq,mask,n,j,sep="\t",file=rows)
            assert all(v==[0,0] for v in counts.values()) and os.path.getsize(base+".bin")==8*size
    assert seen==set(draw)
    with open("checks/%s.vocab"%y,"w",encoding="utf8") as f:
        for w in sorted(words,key=words.get):
            print(w,file=f)
    log("packed",y,len(draw),len(words))

if __name__=="__main__":
    mode,index,side=sys.argv[1:]
    if mode=="extract":
        with open("state/tasks.tsv") as f:
            t=list(csv.DictReader(f,delimiter="\t"))[int(index)]
        shard(t["year"],int(t["first"])+int(side))
    else:
        assert mode=="pack"
        pack(years[2*int(index)+int(side)])
