"""One cache-only pass. Preserve all eligible held-out pages and paired training negatives."""
import bz2
import csv
import gzip
import json
import os
import random
import sys

CACHE = os.environ.get("EF_CACHE", "/nfs/scratch/" + os.environ["USER"] + "/hathi-ef")
TAGS = {"NN", "NNP", "NNS"}


def locate(htid):
    ns, local = htid.split(".", 1)
    clean = local.replace(":", "+").replace("/", "=")
    for key in (clean, clean.replace(".", ",")):
        path = os.path.join(CACHE, ns, key[::3], ns + "." + key + ".json.bz2")
        if os.path.isfile(path):
            return path


def pages(book, target="democracy"):
    for page in book["features"]["pages"]:
        if page.get("calculatedLanguage") != "en" or int(page.get("sentenceCount") or 0) < 3:
            continue
        body = (page.get("body") or {}).get("tokenPosCount") or {}
        yes = any(w.lower() == target and any(tags.get(tag, 0) > 0 for tag in TAGS)
                  for w, tags in body.items())
        yield page["seq"], yes, body


def features(body, target="democracy"):
    counts = {}
    for word, tags in body.items():
        if len(word) < 2 or not word.isalpha() or word.lower() == target:
            continue
        for tag, value in tags.items():
            if tag.startswith(("NN", "VB", "JJ")) and value > 0:
                key = word.lower() + "_" + tag.lower()
                counts[key] = counts.get(key, 0) + int(value)
    return " ".join("%s:%d" % pair for pair in counts.items())


def extract(row, output, target="democracy"):
    htid = row["htid"]
    path = locate(htid)
    if path is None:
        return "missing", 0, 0, 0
    with bz2.open(path, "rt", encoding="utf-8") as stream:
        book = json.load(stream)
    if book["htid"] != htid:
        raise ValueError("HTID mismatch " + htid)
    eligible = list(pages(book, target))
    pos = [p for p in eligible if p[1]]
    neg = [p for p in eligible if not p[1]]
    if row["role"] == "train":
        random.Random(htid).shuffle(neg)
        neg = neg[:3 * len(pos)]
    emitted = 0
    for i, (seq, yes, body) in enumerate(pos + neg):
        tokens = features(body, target)
        if not tokens:
            continue
        tier = 0 if yes else (1 if i < 2 * len(pos) else 2)
        output.write("%s\t%s\t%d\t%s\n" % (htid, seq, tier, tokens))
        emitted += 1
    return "read", len(eligible), len(pos), emitted


def run(shard):
    with open("results/draw.tsv") as f:
        rows = [r for r in csv.DictReader(f, delimiter="\t") if int(r["shard"]) == shard]
    prefix = "results/shard-%02d" % shard
    with open(prefix + ".tsv.part", "w") as audit:
        handles = {}
        try:
            for row in rows:
                key = prefix + "-" + row["period"] + ".gz"
                if key not in handles:
                    handles[key] = gzip.open(key + ".part", "wt", compresslevel=1, encoding="utf-8")
                result = extract(row, handles[key])
                print(row["htid"], *result, sep="\t", file=audit)
        finally:
            for handle in handles.values():
                handle.close()
    for key in handles:
        os.replace(key + ".part", key)
    os.replace(prefix + ".tsv.part", prefix + ".tsv")
    print("shard", shard, "volumes", len(rows), flush=True)


if __name__ == "__main__":
    run(int(sys.argv[1]))
