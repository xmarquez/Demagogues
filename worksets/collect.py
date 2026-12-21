"""One EF2 Solr export at a time. All paths relative to the private run root."""
import datetime
import gzip
import json
import os
from pathlib import Path
import subprocess
import time
import urllib.parse

TERMS = "democracy democratic liberty freedom equality suffrage representation republic republican aristocracy monarchy dictatorship tyranny".split()
YEARS = list(range(1700,2020,10))
ORDER = [1830,1790,1860,1940,1990] + [y for y in YEARS if y not in (1830,1790,1860,1940,1990)]
CORE = "solr345678-faceted-htrc-full-ef2-shards24x2"

def log(*args):
    print(datetime.datetime.utcnow().isoformat(timespec="seconds")+"Z", *args, flush=True)

def url(term, year):
    if term not in TERMS or year not in YEARS:
        raise ValueError((term,year))
    dates = " OR ".join("(volumepubDate_txt:%d)"%y for y in range(year,year+10))
    q = "((%s) AND (en_htrctokentext:%s))"%(dates,term)
    expr = ('rollup(search(%s,qt="/export",q="%s",sort="volumeid_s asc",'
            'fl="volumeid_s,id",indent="off",wt="json"),over="volumeid_s",count(*))')%(CORE,q)
    return "https://solr2.htrc.illinois.edu/robust-solr8/"+CORE+"/stream?expr="+urllib.parse.quote(expr,safe=":/(),=*")

def parse(path):
    with open(str(path),encoding="utf-8") as stream:
        docs = json.load(stream)["result-set"]["docs"]
    if not docs or docs[-1].get("EOF") is not True or "EXCEPTION" in docs[-1]:
        raise ValueError("Missing clean Solr EOF")
    result = {}
    for row in docs[:-1]:
        if "EXCEPTION" in row or "EOF" in row:
            raise ValueError("Unexpected Solr response")
        htid, count = row["volumeid_s"], row["count(*)"]
        if not isinstance(htid,str) or "." not in htid or any(c in htid for c in "\t\n\r\x00"):
            raise ValueError("Invalid volume ID")
        if type(count) is not int or count<=0 or htid in result:
            raise ValueError("Invalid or repeated count for "+htid)
        result[htid] = count
    return result

def collect(term, year):
    stem = "%s-%s"%(term,year)
    dest = Path("raw",stem+".tsv.gz")
    if dest.exists():
        return
    if term=="democracy":
        raise RuntimeError("Missing archived democracy slice")
    seed = Path("seed",stem+"s.json")
    part = Path("raw",stem+".json.part")
    start = time.monotonic()
    if not seed.exists():
        subprocess.run(["curl","--fail","--silent","--show-error","--connect-timeout","20",
                        "--max-time","10800","--speed-limit","50","--speed-time","450",
                        "--max-filesize","268435456","-o",str(part),url(term,year)],check=True)
    result = parse(seed if seed.exists() else part)
    if not result and year >= 1850:
        raise ValueError("Unexpected empty modern workset")
    tmp = str(dest)+".part"
    with gzip.open(tmp,"wt",encoding="utf-8",compresslevel=3) as out:
        for key in sorted(result):
            out.write("%s\t%d\n"%(key,result[key]))
    os.replace(tmp,str(dest))
    if not seed.exists():
        part.unlink()
    log("export",stem,len(result),"volumes",round(time.monotonic()-start,1),"seconds")

def fetch(years):
    # Resume from whole validated decades. Keep retries serial and bounded.
    pending = [(term,y) for y in years for term in TERMS[1:]
               if not Path("raw","%s-%d.tsv.gz"%(term,y)).exists()]
    failures = 0
    for attempt in range(3):
        skipped = []
        for term,y in pending:
            try:
                collect(term,y)
                failures = 0
            except (ValueError,KeyError,TypeError,subprocess.CalledProcessError) as exc:
                log("export error",term,y,str(exc)[:400])
                skipped.append((term,y))
                failures += 1
                if failures>=4:
                    raise RuntimeError("Four successive export failures. Check service before resuming.")
                time.sleep(20)
        if not skipped:
            return
        pending = skipped
    raise RuntimeError("Unfinished exports: "+repr(pending))
