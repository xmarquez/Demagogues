"""Download the missing volumes with several rsync streams, check each file, and add it to the shared cache.

Usage: sync.py STREAMS [LIMIT]. Safe to stop and resubmit: volumes already cached are skipped.
"""
import concurrent.futures as cf
import fcntl
import itertools
import os
import re
import subprocess
import sys
import tempfile
import threading
import time
from pathlib import Path

import files
from common import find, log, rows
from files import publish, scratch, space, stub, validate

BLOCK = 1024
WAITS = (60, 120, 300, 600, 900, 900)  # about 48 minutes, then stop rather than hold idle CPUs


def pull(ids, folder):
    """One rsync request. Returns the volumes the server refused; retries when the server itself is failing."""
    manifest = folder / "paths"
    manifest.write_text("".join(stub(h) + "\n" for h in ids))
    cmd = ["rsync", "-rt", "--timeout=240", "--contimeout=30", "--files-from=" + str(manifest), files.SERVER,
           str(folder) + "/"]
    for wait in WAITS + (None,):
        p = subprocess.run(cmd, stdout=subprocess.DEVNULL, stderr=subprocess.PIPE)
        lost = [h for h in ids if not (folder / stub(h)).is_file()]
        # 23 and 24: finished, but some files were refused or absent. Many at once means a server fault.
        if p.returncode == 0 and not lost or p.returncode in (23, 24) and len(lost) <= max(5, len(ids) // 20):
            return lost
        note = re.sub(r"\s+", " ", p.stderr.decode(errors="replace"))[-300:]
        log("rsync", p.returncode, "lost", len(lost), note)
        if wait is None:
            raise RuntimeError("The server is still failing. Resubmit later to continue.")
        time.sleep(wait)


def store(item):
    htid, path = item
    try:
        digest = validate(path, htid)
        size = path.stat().st_size
        publish(path, htid)
        return htid, size, digest
    except (ValueError, OSError, EOFError) as e:
        return htid, 0, repr(e)[:200]


def handle(ids):
    """Download one block, then check it in the shared worker processes."""
    space()
    # Checked per block: one task per volume for the whole list once took more than 4 GB.
    ids = [h for h, path in zip(ids, CHECKS.map(find, ids, chunksize=64)) if path is None]
    if not ids:
        return [], set(), 0, 0
    with tempfile.TemporaryDirectory(dir=scratch(), prefix="au-") as tmp:
        folder = Path(tmp)
        with STREAMS:  # only this many downloads at once; other blocks can be checked meanwhile
            began = time.monotonic()
            lost = set(pull(ids, folder))
        fetched = time.monotonic()
        done = list(CHECKS.map(store, [(h, folder / stub(h)) for h in ids if h not in lost], chunksize=16))
    return done, lost, fetched - began, time.monotonic() - fetched


def main(streams, limit=None):
    global CHECKS, STREAMS
    STREAMS = threading.Semaphore(streams)
    pending = [r["htid"] for r in rows("state/missing.tsv")][:limit]
    blocks = [pending[i:i + BLOCK] for i in range(0, len(pending), BLOCK)]
    log("streams", streams, "listed", len(pending), "blocks", len(blocks))
    began, count, size, bad = time.monotonic(), 0, 0, 0
    # Checking takes more time than downloading, so give it every CPU. Start the processes before any threads.
    workers = int(os.environ.get("SLURM_CPUS_PER_TASK", "2"))
    CHECKS = cf.ProcessPoolExecutor(workers)
    list(CHECKS.map(abs, range(workers * 4)))
    with CHECKS, cf.ThreadPoolExecutor(2 * streams) as pool, open("state/added.tsv", "a") as ledger, \
            open("state/failed.tsv", "a") as failed:
        # Hand out blocks as others finish, so millions of volumes don't pile up in memory.
        # Create state/STOP to finish the running blocks, record them and stop.
        queue = itertools.takewhile(lambda b: not os.path.exists("state/STOP"), blocks)
        jobs = {pool.submit(handle, b) for b in itertools.islice(queue, 2 * streams)}
        i = 0
        try:
            while jobs:
                job = next(cf.as_completed(jobs))
                jobs.remove(job)
                done, lost, down, check = job.result()
                i += 1
                jobs.update(pool.submit(handle, b) for b in itertools.islice(queue, 1))
                for htid, n, note in done:
                    print(htid, n, note, sep="\t", file=ledger if n else failed)
                    count, size, bad = count + (n > 0), size + n, bad + (n == 0)
                for htid in sorted(lost):
                    print(htid, 0, "not sent by the server", sep="\t", file=failed)
                bad += len(lost)
                ledger.flush()
                failed.flush()
                rate = count / (time.monotonic() - began)
                log("block", i, len(blocks), "added", count, "failed", bad, "GB", round(size / 1e9, 2), "files/s",
                    round(rate, 1), "download", round(down), "check", round(check))
        except BaseException:
            for job in jobs:
                job.cancel()
            raise
    log("stopped early" if os.path.exists("state/STOP") else "done", count, "added", bad, "failed")


if __name__ == "__main__":
    with open("state/run.lock", "a") as lock:
        fcntl.flock(lock, fcntl.LOCK_EX | fcntl.LOCK_NB)
        main(int(sys.argv[1]), int(sys.argv[2]) if len(sys.argv) > 2 else None)
