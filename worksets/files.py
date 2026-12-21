"""Additive EF 2.0 transfers. No --delete and no replacement of existing paths."""
import bz2
import hashlib
import json
import os
from pathlib import Path
import re
import shutil
import subprocess
import tempfile
import time

from collect import log

SERVER = "data.analytics.hathitrust.org::features-2020.03/"
RESERVE = 300 * 1024**3
CACHE = Path("cache")
SUFFIX = ".json.bz2"

def stub(htid, legacy=False):
    ns, code = htid.split(".",1)
    if not re.fullmatch("[a-zA-Z0-9_-]+",ns) or not code or any(c.isspace() for c in code):
        raise ValueError("Unexpected EF identifier: "+repr(htid))
    key = code.replace(":","+").replace("/","=")
    if not legacy:
        key = key.replace(".",",")
    if key[::3] in (".","..") or "\x00" in key:
        raise ValueError(htid)
    return ns+"/"+key[::3]+"/"+ns+"."+key+SUFFIX

def space():
    free = shutil.disk_usage(str(CACHE)).free
    if free < RESERVE:
        raise RuntimeError("Scratch reserve reached. Pause before requesting further files.")
    return free

def validate(source, htid):
    # Reading through EOF checks bzip block and stream CRCs. Avoid expanding
    # a whole volume into a Python object tree merely to inspect the header.
    with bz2.open(str(source),"rb") as f:
        header = f.read(1024*1024)
        match = re.search(rb'"htid"\s*:\s*("(?:[^"\\]|\\.)*")',header)
        if not match or json.loads(match.group(1)) != htid:
            raise ValueError("Missing or incorrect embedded HTID: "+htid)
        while f.read(1024*1024):
            pass
    digest = hashlib.sha256()
    with source.open("rb") as f:
        for part in iter(lambda:f.read(1024*1024),b""):
            digest.update(part)
    return digest.hexdigest()

def publish(source, htid, root=CACHE):
    path = root/stub(htid)
    path.parent.mkdir(parents=True,exist_ok=True)
    # Place a private copy beside the final destination before publishing with
    # a no-clobber hard link, including when the staging disk is node-local.
    with tempfile.NamedTemporaryFile(dir=str(path.parent),prefix=".ef-",delete=False) as f:
        temp = Path(f.name)
        try:
            with source.open("rb") as src:
                shutil.copyfileobj(src,f)
        except BaseException:
            temp.unlink()
            raise
    try:
        try:
            os.link(str(temp),str(path))
        except FileExistsError:
            if not path.is_file() or path.stat().st_size != source.stat().st_size:
                raise ValueError("Conflicting pre-existing file: "+str(path))
            return False
        return True
    finally:
        temp.unlink()

def download(ids, folder):
    if not 0<len(ids)<=4096:
        raise ValueError("Expected a bounded non-empty list")
    paths = sorted(stub(h) for h in ids)
    manifest = folder/"batch.paths"
    manifest.write_text("".join(p+"\n" for p in paths),encoding="utf-8")
    cmd = ["rsync","-rt","--timeout=240","--contimeout=30","--stats",
           "--files-from="+str(manifest),SERVER,str(folder)+"/"]
    for i in range(3):
        p = subprocess.run(cmd,stdout=subprocess.PIPE,stderr=subprocess.STDOUT)
        if p.returncode==0:
            return
        log("rsync",p.returncode,p.stdout.decode(errors="replace")[-800:])
        if i<2:
            time.sleep(30*(i+1))
    raise RuntimeError("rsync failed three times")

def scratch():
    tmp = os.environ.get("SLURM_TMPDIR",os.environ.get("TMPDIR","/tmp"))
    if not os.path.isdir(tmp) or shutil.disk_usage(tmp).free<15*1024**3:
        tmp="state"
    return tmp
