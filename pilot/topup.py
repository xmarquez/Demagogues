"""Stage missing pilot volumes beside the frozen cache using EF 2.0 only."""
import csv
import glob
import gzip
import os
import subprocess
import extract

missing = set()
for filename in glob.glob("results/shard-*.tsv"):
    with open(filename) as stream:
        missing.update(line.split("\t")[0] for line in stream if "\tmissing\t" in line)
with open("results/draw.tsv") as f:
    rows = [r for r in csv.DictReader(f, delimiter="\t") if r["htid"] in missing]
assert len(rows) == len(missing)
extract.CACHE = os.path.abspath("topup")
os.makedirs(extract.CACHE, exist_ok=True)
needed = [row for row in rows if extract.locate(row["htid"]) is None]
with open("results/topup.paths", "w") as f:
    for row in needed:
        ns, local = row["htid"].split(".", 1)
        key = local.translate(str.maketrans(":/.", "+=,"))
        print(ns + "/" + key[::3] + "/" + ns + "." + key + ".json.bz2", file=f)
if needed:
    subprocess.check_call(["rsync", "-a", "--timeout=180", "--contimeout=30",
                           "--files-from=results/topup.paths",
                           "data.analytics.hathitrust.org::features-2020.03/", extract.CACHE + "/"])
if any(extract.locate(row["htid"]) is None for row in rows):
    raise RuntimeError("Incomplete supplement. Stop before building matrices.")
with open("results/topup.tsv", "w") as audit:
    for year in sorted(set(r["period"] for r in rows)):
        with gzip.open("results/topup-" + year + ".gz", "wt", compresslevel=1, encoding="utf-8") as output:
            for row in rows:
                if row["period"] == year:
                    print(row["htid"], *extract.extract(row, output), sep="\t", file=audit)
print("Requested", len(needed), "files and processed", len(rows))
