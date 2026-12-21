"""Verify the independent catalogue filter against the full July workset."""
import gzip
from pathlib import Path

def lines(file):
    with open(str(file),"rb") as f:
        return {k.rstrip() for k in f}

if __name__=="__main__":
    july = lines("state/july.ids")
    matched = set()
    for y in range(1700,2020,10):
        known = lines("state/%d.ids"%y)
        with gzip.open("raw/democracy-%d.tsv.gz"%y,"rb") as f:
            rows = {r.split(b"\t")[0] for r in f}
        matched.update(rows.intersection(known))
    print(len(matched),"eligible",len(july-matched),"missing",len(matched-july),"extra")
    if matched!=july or len(july)!=1560224:
        for name,ids in [("missing",july-matched),("extra",matched-july)]:
            with open("state/"+name+".txt","wb") as out:
                for k in sorted(ids):
                    out.write(k+b"\n")
        raise ValueError("Catalogue mismatch")
    Path("state/checked").touch()
