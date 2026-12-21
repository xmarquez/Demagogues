"""Build a lossless untrimmed sparse page matrix per decade, streamed in row order."""
import array
import gzip
import os
import sys

def build(period, shards):
    base = "results/" + str(period)
    vocab = {}
    with open(base + ".bin", "wb") as binary, open(base + ".tsv", "w") as labels:
        print("htid", "seq", "tier", "size", sep="\t", file=labels)
        paths = ["results/shard-%02d-%s.gz" % (s, period) for s in range(shards)]
        extra = "results/topup-" + str(period) + ".gz"
        if os.path.exists(extra):
            paths.append(extra)
        for path in paths:
            with gzip.open(path, "rt", encoding="utf-8") as stream:
                for line in stream:
                    htid, seq, tier, row = line.rstrip().split("\t")
                    items = array.array("i")
                    for token in row.split():
                        word, freq = token.rsplit(":", 1)
                        items.append(vocab.setdefault(word, len(vocab) + 1))
                        items.append(int(freq))
                    assert items.itemsize == 4
                    if sys.byteorder != "little":
                        items.byteswap()
                    binary.write(items.tobytes())
                    print(htid, seq, tier, len(items)//2, sep="\t", file=labels)
    with open(base + ".vocab", "w", encoding="utf-8") as output:
        for word in sorted(vocab, key=vocab.get):
            print(word, file=output)
    print(period, len(vocab), os.path.getsize(base + ".bin"), flush=True)

if __name__ == "__main__":
    build(sys.argv[1], int(sys.argv[2]))
