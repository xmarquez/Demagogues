"""Recover the frozen missing list from HTRC's mirror of the same 2020.03 release."""
from pathlib import Path
import hashlib, tempfile
import files
from shared20.extend import rows, state
from v5.design import sync, check

# Source: https://github.com/htrc/HTMetadata-Bookworm/blob/master/generator.py
files.SERVER = "queenpalm.ischool.illinois.edu::features-2020.03/"
sample = [line.rstrip().split("\t") for line in open("pilot/state/added.tsv")][::900]
with tempfile.TemporaryDirectory(dir=files.scratch()) as work:
    files.download([h for h,n,digest in sample],Path(work))
    for h,n,digest in sample:
        copy = Path(work) / files.stub(h)
        assert copy.stat().st_size == int(n)
        assert hashlib.sha256(copy.read_bytes()).hexdigest() == digest
print("Verified",len(sample),"reference files byte for byte",flush=True)
ids = [a["htid"] for a in rows(state / "missing.tsv")]
assert len(set(ids)) == len(ids) == 27427
missing = [h for h in ids if not check(h)]
sync(missing,state)
assert all(check(h) for h in ids)
print("Verified availability",len(ids),flush=True)
