"""Local checks without the network or the cluster. Run: py -B authority/test.py"""
import bz2
import gzip
import json
import os
import sys
import tempfile
import types
import unittest
from pathlib import Path
from unittest import mock

HERE = Path(__file__).resolve().parent
sys.path[:0] = [str(HERE), str(HERE.parent / "worksets")]
sys.modules.setdefault("fcntl", types.ModuleType("fcntl"))  # absent on Windows
sys.path.insert(0, str(HERE.parent))
os.environ.setdefault("USER", "nobody")  # pilot/extract.py asks for it, and Windows has none
import choose
import extra
import files
import languages
import order
import pages
import rest
import scan
import sync


def page(tokens, language="en", sentences=3):
    return {"seq": "1", "calculatedLanguage": language, "sentenceCount": sentences, "body": {"tokenPosCount": tokens}}


class Test(unittest.TestCase):
    def setUp(self):
        self.home, self.tmp = os.getcwd(), tempfile.TemporaryDirectory()
        os.chdir(self.tmp.name)
        for d in ("state", "cache", "server"):
            os.mkdir(d)

    def tearDown(self):
        os.chdir(self.home)
        self.tmp.cleanup()

    def test_order(self):
        volumes = [("a.%d" % i, "b%d" % (i // 3)) for i in range(60)]
        first = list(order.shuffled(1900, volumes))
        self.assertEqual(first, list(order.shuffled(1900, volumes[::-1])))
        self.assertNotEqual(first, list(order.shuffled(1910, volumes)))
        self.assertEqual(sorted(h for *_, h in first), sorted(h for h, b in volumes))
        self.assertEqual({r for r, *_ in first}, set(range(1, 21)))

    def test_scan(self):
        book = {"features": {"pages": [
            page({"Authority": {"NNP": 1}, "authoritarian": {"JJ": 2}}), page({"AUTHORITY": {"NN": 1}}, sentences=2),
            page({"authority": {"NN": 1}}, language="fr"), page({"authoritarian": {"NN": 1}}), page({})]}}
        n = scan.count(book)
        self.assertEqual(n[:5], [4, 3, 2, 1, 0])
        k = 2 + 3 * scan.WORDS.index("authoritarian")
        self.assertEqual(n[k:k + 3], [2, 1, 1])

    def test_scan_rest(self):
        for d in ("order", "cache"):
            os.makedirs(d, exist_ok=True)
        ids = ["a.%d" % i for i in range(6)]
        with gzip.open("order/1900.tsv.gz", "wt") as f:
            f.write("rank\tturn\tbib\thtid\n1\t1\tx\ta.0\n1\t2\tx\ta.1\n2\t1\ty\ta.2\n3\t1\tz\ta.3\n3\t2\tz\ta.4\n"
                    "4\t1\tw\ta.5\n")
        Path("state/failed.tsv").write_text("a.5\trefused\n")
        for h in ids[:5]:
            path = Path("cache") / files.stub(h)
            path.parent.mkdir(parents=True, exist_ok=True)
            path.write_bytes(bz2.compress(json.dumps(
                {"htid": h, "features": {"pages": [page({"authority": {"NN": 1}})]}}).encode()))
        (Path("cache") / files.stub("a.3")).write_bytes(b"not a volume")

        def scanned(folder):
            return sorted(r["htid"] for p in Path(folder).glob("*/*.tsv") for r in scan.rows(p))

        with mock.patch.object(scan, "YEARS", [1900]), mock.patch.object(scan, "TRANCHE", 2), \
                mock.patch.object(scan, "log"):
            self.assertEqual([h for *_, h in scan.volumes()], ["a.1", "a.3", "a.4", "a.5"])  # a.0 and a.2 were done
            for shard in range(2):
                scan.main(shard, 2)
            self.assertEqual(scanned("scan"), ["a.1", "a.4"])
            self.assertEqual([r["htid"] for p in Path("scan").glob("*/*.damaged") for r in scan.rows(p)], ["a.3"])
            scan.main(0, 1, 1)
            self.assertEqual(scanned("trial"), ["a.1"])
            Path("state/failed.tsv").write_text("")
            with self.assertRaises(SystemExit):  # a.5 is neither downloaded nor explained
                scan.main(0, 1)
            self.assertFalse(Path("scan/1/0000.tsv").exists())

    def run_sync(self, ids, failures=0, refuse=(), damage=()):
        left = [failures]

        def rsync(cmd, **_):
            folder = Path(cmd[-1])
            if left[0]:
                left[0] -= 1
                return types.SimpleNamespace(returncode=5, stderr=b"@ERROR: Unknown module")
            asked = set((folder / "paths").read_text().split())
            for h in ids:
                if h not in refuse and files.stub(h) in asked:
                    path = folder / files.stub(h)
                    path.parent.mkdir(parents=True, exist_ok=True)
                    data = bz2.compress(json.dumps({"htid": h}).encode())
                    path.write_bytes(data[:-6] if h in damage else data)
            return types.SimpleNamespace(returncode=23 if refuse else 0, stderr=b"")

        Path("state/missing.tsv").write_text("htid\n" + "".join(h + "\n" for h in ids))
        with mock.patch.object(sync.subprocess, "run", rsync), mock.patch.object(sync.time, "sleep"), \
                mock.patch.object(sync, "space"), mock.patch.object(sync, "scratch", lambda: "state"), \
                mock.patch.object(sync, "log"):
            sync.main(2)

    def test_sync(self):
        ids = ["abc.%d" % i for i in range(40)]
        self.run_sync(ids, failures=2, refuse=ids[:2], damage=ids[2:3])
        self.assertEqual(sum((Path("cache") / files.stub(h)).exists() for h in ids), 37)
        self.assertEqual(len(Path("state/added.tsv").read_text().splitlines()), 37)
        self.assertEqual(len(Path("state/failed.tsv").read_text().splitlines()), 3)
        self.run_sync(ids[:3])  # a second run asks only for what is still missing
        self.assertTrue(all((Path("cache") / files.stub(h)).exists() for h in ids))

    def test_many_blocks(self):
        ids = ["abc.%d" % i for i in range(53)]
        with mock.patch.object(sync, "BLOCK", 5):
            self.run_sync(ids)
        self.assertEqual(len(set(Path("state/added.tsv").read_text().splitlines())), 53)

    def test_stop(self):
        Path("state/STOP").touch()
        self.run_sync(["abc.1", "abc.2"])
        self.assertEqual(Path("state/added.tsv").read_text(), "")

    def test_rest(self):
        os.mkdir("order")
        with gzip.open("order/1900.tsv.gz", "wt") as f:
            f.write("rank\tturn\tbib\thtid\n1\t1\tx\tz.9\n1\t2\tx\ta.b.1\n2\t1\ty\ta.2\n3\t1\tw\ta.3\n")
        names = {os.path.basename(files.stub("a.b.1", True)), os.path.basename(files.stub("a.3"))}
        with mock.patch.object(rest, "BAND", 1):
            self.assertEqual([h for *_, h in sorted(rest.wanted(names, [1900]))], ["z.9", "a.2"])
        self.assertEqual([h for *_, h in sorted(rest.wanted(names, [1900]))], ["a.2", "z.9"])

    def test_extra(self):
        def line(htid, imprint, year, form="BK", lang="eng"):
            f = [""] * 26
            f[0], f[3], f[12], f[16], f[18], f[19] = htid, "r" + htid, imprint, year, lang, form
            return "\t".join(f) + "\n"

        kept_out = [line("a.1", "Knopf", "1950"), line("a.2", "Knopf, 1962", "1950"), line("a.3", "", "1880", "MU"),
                    line("a.4", "n.d.", "1900")]
        others = [line("b.1", "Knopf, 1950", "1950"), line("b.2", "Knopf", "1950", "SE"), line("b.3", "Knopf", ""),
                  line("b.4", "Knopf", "1950", lang="fre"), line("b.5", "Knopf", "1650"), line("b.6", "Knopf", "9999")]
        with gzip.open("catalogue.txt.gz", "wt") as f:
            f.writelines(kept_out + others)
        Path("release.txt").write_text("".join(files.stub(h) + "\n" for h in ("a.1", "a.2", "a.3", "b.1", "b.2")))
        path = Path("cache") / files.stub("a.3")
        path.parent.mkdir(parents=True)
        path.write_bytes(b"x")
        with mock.patch.object(extra, "log"):
            extra.main()
        self.assertEqual([r["htid"] for r in scan.rows("state/supplement.tsv")], ["a.1", "a.2", "a.3", "a.4"])
        self.assertEqual([r["htid"] for r in scan.rows("state/missing.tsv")], ["a.1", "a.2"])
        with mock.patch.object(extra, "log"):
            extra.main("serials")
        self.assertEqual([r["htid"] for r in scan.rows("state/missing.tsv")], ["b.2"])

    def test_languages(self):
        def line(htid, bib, year, lang, form="BK"):
            f = [b""] * 26
            f[0], f[3], f[16], f[18], f[19] = htid, bib, year, lang, form.encode()
            return b"\t".join(f) + b"\n"
        read = lambda *a: languages.volume(line(*a), {"fre", "ger"})
        self.assertEqual(read(b"a.1", b"r1", b"1789", b"fre"), ("a.1", "r1", "1789", "fre", "BK"))
        self.assertIsNone(read(b"a.2", b"r1", b"1789", b"eng"))
        self.assertIsNone(read(b"a.3", b"r1", b"1699", b"ger"))
        self.assertIsNone(read(b"a.4", b"r1", b"9999", b"ger"))
        rows = [("a.%d" % i, "r%d" % (i // 3), "1800", "fre" if i % 2 else "ger", "SE" if i // 3 % 4 == 0 else "BK") for i in range(600)]
        with mock.patch.object(extra, "BAND", 100):
            listed = languages.order(rows)
        self.assertEqual(sorted(h for _, _, h in listed), sorted(r[0] for r in rows))  # everything, once
        record, form = {r[0]: r[1] for r in rows}, {r[0]: r[4] for r in rows}
        self.assertEqual([form[h] for _, _, h in listed], ["BK"] * 450 + ["SE"] * 150)  # books first
        self.assertEqual([b for b, _, _ in listed], sorted(b for b, _, _ in listed))
        self.assertEqual(len({(record[h], b) for b, _, h in listed}), 200)  # each record in one band

    def test_extra_bands(self):
        volumes = [("r%d" % (i // 7), "a.%d" % i) for i in range(700)]
        with mock.patch.object(extra, "BAND", 100):
            band = extra.bands(volumes)
            self.assertEqual(band, extra.bands(volumes[::-1]))
        sizes = [7 * list(band.values()).count(b) for b in range(7)]
        self.assertEqual(sum(sizes), 700)
        self.assertTrue(all(93 <= n <= 107 for n in sizes[:-1]), sizes)

    def test_sizes(self):
        self.assertEqual(choose.sizes(4070), (200, 120, 3000))
        self.assertEqual(choose.sizes(4069)[2], 2000)
        self.assertEqual(choose.sizes(440), (88, 52, 150))
        self.assertEqual(choose.sizes(3)[2], 0)

    def test_draw(self):
        groups = {"r%03d" % i: ["a.%d" % i, "b.%d" % i][:1 + i % 2] for i in range(300)}
        used = {"r000", "r001"}
        test, calibrate, cap, n, rows, members = choose.draw("authority-1900", groups, used)
        self.assertEqual((test, calibrate, cap, n), (59, 35, 150, 298))
        self.assertEqual((rows, members), choose.draw("authority-1900", groups, used)[4:])
        role = {}
        for htid, bib, r in rows:
            self.assertIn(htid, groups[bib])
            self.assertEqual(role.setdefault(bib, r), r)  # a record keeps one role
        self.assertFalse(used & set(role))
        self.assertEqual([list(role.values()).count(r) for r in ("test", "calibrate")], [59, 35])
        for i in range(1, 6):
            mine = [b for _, b, k, _ in members if k == i]
            self.assertEqual((len(mine), len(set(mine))), (150, 150))
        self.assertEqual({h for h, _, _, _ in members}, {h for h, _, r in rows if r == "train"})

    def test_labels(self):
        book = {"features": {"pages": [page({"Authoritarian": {"JJ": 1}}), page({"authoritarian": {"NN": 1}}),
                                       page({"authoritarian": {"VB": 1}}), page({"authority": {"JJ": 1}})]}}
        label = lambda word: [yes for _, yes, _ in pages.extract.pages(book, word)]
        with mock.patch.object(pages.extract, "TAGS", pages.tags_for("authoritarian")):
            self.assertEqual(label("authoritarian"), [True, True, False, False])
        with mock.patch.object(pages.extract, "TAGS", pages.tags_for("authority")):
            self.assertEqual(label("authority"), [False] * 4)

    def test_outage(self):
        with self.assertRaises(RuntimeError):
            self.run_sync(["abc.1"], failures=99)


if __name__ == "__main__":
    unittest.main()
