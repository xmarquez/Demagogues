"""Run: py -B corpus/test.py. The table test needs the container and is skipped elsewhere."""
import gzip
import os
import sys
import tempfile
import unittest
from pathlib import Path

HERE = Path(__file__).resolve().parent
sys.path[:0] = [str(HERE), str(HERE.parent / "worksets")]
from count import COUNTS, WIDTH, count
from dates import best_year, imprint_years, is_open, label_years

try:
    import duckdb
    import index
    import volumes
except ImportError:
    duckdb = None
NONE = (None, None)


class Dates(unittest.TestCase):
    def test_labels(self):
        for label, years in {
            "1943-1945": (1943, 1945), "v.62 no.24 1964/1965-1965/1966": (1964, 1966), "v.41 1968-72": (1968, 1972),
            "V41PT4 1872": (1872, 1872), "1904-5": (1904, 1905), "1999-00": (1999, 2000), "no.560 yr.1932": (1932, 1932),
            "1973-1977NO1 1977NO3-1982NO3": (1973, 1982), "1921V1": (1921, 1921), "v.1981(1953)": (1953, 1953),
            "no.5140-5142 1955": (1955, 1955), "2086:v.1 (1981)": (1981, 1981), "v.3-15(1951-1958)": (1951, 1958),
            "no.2016-2019:A": NONE, "v.2:2000-2999": NONE, "v.4pp.1643-1949": NONE, "v.2002": NONE, "v.3": NONE, "": NONE,
            "no. 2007": NONE, "c.1 1890-12": (1890, 1890),
        }.items():
            self.assertEqual(label_years(label), years, label)

    def test_imprints(self):
        for imprint, years in {
            "Knopf, 1958.": (1958, 1958), "N. Prevost, 1731-1734.": (1731, 1734), "J. Nourse [etc.] 1763-83.": (1763, 1783),
            "[c1978- ]": (1978, 1978), "Knopf": NONE, "University of Illinois High School, 1921-[195-?]": (1921, 1921),
        }.items():
            self.assertEqual(imprint_years(imprint), years, imprint)

    def test_open(self):
        for imprint, answer in {"London, 1851-": True, "[c1978- ]": True, "1913-1935.": False, "Knopf, 1958.": False,
                                "G.P.O., 1921-[195-?]": False, "Knopf": False, "1920- .": True}.items():
            self.assertEqual(is_open(imprint), answer, imprint)

    def test_best_year(self):
        # A university catalogue filed as a book under the year the series began.
        self.assertEqual(best_year(1836, False, (1943, 1945), (1836, 1836))[:3], (1945, "label", "high"))
        self.assertEqual(best_year(1965, False, (1965, 1966), (1965, 1965))[:3], (1965, "catalogue", "high"))
        self.assertEqual(best_year(1882, False, (1882, 1888), (1882, 1882))[:3], (1888, "label", "medium"))
        # Serials keep the catalogue year.
        self.assertEqual(best_year(1935, True, (1988, 1988), (1913, 1935))[0], 1935)
        self.assertEqual(best_year(1912, True, (1912, 1912), (1958, 1958)), (1912, "catalogue", "low", "imprint later"))
        # An index of 1788 published in 1983, and a plain book.
        self.assertEqual(best_year(1788, False, NONE, (1983, 1983))[:3], (1983, "imprint", "medium"))
        self.assertEqual(best_year(1958, False, NONE, (1958, 1958)), (1958, "catalogue", "high", ""))
        self.assertEqual(best_year(1753, False, NONE, (1733, 1753))[2], "medium")
        self.assertEqual(best_year(1753, False, (1733, 1733), (1733, 1753)), (1733, "label", "medium", "label earlier"))
        self.assertEqual(best_year(1760, False, (1738, 1738), (1760, 1760)), (1760, "catalogue", "low", "label earlier"))
        # "v.46" of a serial dated by its first year.
        self.assertEqual(best_year(1851, True, NONE, (1851, 1851), True)[2], "low")
        self.assertEqual(best_year(1851, False, NONE, (1851, 1851), True)[2], "medium")
        self.assertEqual(best_year(1900, False, NONE, NONE)[2:], ("low", "nothing to check it against"))
        self.assertEqual(best_year(1900, False, NONE, (1850, 1850))[2:], ("low", "imprint earlier"))


def page(sentences=3, language="en", **tokens):
    return {"calculatedLanguage": language, "sentenceCount": sentences, "body": {"tokenPosCount": tokens}}


# Made-up pages with known answers, in the order of COUNTS.
PAGES = [
    page(Democracy={"NNP": 2}, democracy={"VB": 1}, authoritarian={"NN": 1, "JJ": 3}),  # lower case and noun, but not together
    page(democracy={"NN": 1}, DEMOCRACY={"JJ": 1}, Authoritarians={"NNPS": 1}),
    page(2, democracy={"NN": 5}, authoritarian={"JJ": 1}),                              # too short to use
    page(language="fr", democracy={"NN": 9}),                                           # not English
    page(authoritarian={"JJ": 1}, **{"1973": {"CD": 1}, "1850": {"CD": 2}}),
    {"calculatedLanguage": "en", "sentenceCount": None, "body": None},
]
ANSWERS = {"democracy": (3, 2, 2, 1, 1, 2, 1, 10), "authoritarian": (3, 2, 1, 2, 0, 2, 1, 6), "authoritarians": (1, 1, 0, 0, 0, 0, 0, 1),
           "1973": (1, 1, 0, 0, 0, 0, 0, 1), "1850": (1, 1, 0, 0, 0, 0, 0, 2)}


class Counting(unittest.TestCase):
    def test_count(self):
        facts, total = count({"features": {"pages": PAGES}}, 1850)
        unpack = lambda n: tuple(int.from_bytes(n.to_bytes(WIDTH, "little")[4 * i:4 * i + 4], "little") for i in range(len(COUNTS)))
        self.assertEqual({w: unpack(n) for w, n in total.items()}, ANSWERS)
        self.assertEqual(facts, {"pages": 6, "english_pages": 5, "usable_pages": 3, "year_pages": 1, "late_year_pages": 1})


@unittest.skipIf(duckdb is None, "needs the container")
class Index(unittest.TestCase):
    def test_build(self):
        import bz2
        import json
        import pyarrow as pa
        import pyarrow.parquet as pq
        import files
        home, cache = os.getcwd(), files.CACHE
        with tempfile.TemporaryDirectory() as tmp:
            os.chdir(tmp)
            files.CACHE = Path("cache")
            try:
                os.makedirs("state")
                ids = ["a.%d" % i for i in range(5)]
                pq.write_table(pa.table({"vol": pa.array(range(1, 6), pa.int32()), "htid": ids, "best_year": pa.array([1850] * 5, pa.int16()),
                                         "part": ["main"] * 5, "serial_type": ["book"] * 5, "bib": ["r1", "r1", "r2", "r3", "r4"], "random_key": [1, 1, 2, 3, 4],
                                         "date_confidence": ["high"] * 5}), "volumes.parquet")
                for i in ids:
                    path = files.CACHE / files.stub(i)
                    path.parent.mkdir(parents=True, exist_ok=True)
                    extra = [page(**{"\ud800x" if i == "a.3" else "zoo": {"NN": 1}})]
                    path.write_bytes(bz2.compress(json.dumps({"htid": i, "metadata": {"pubDate": 1850}, "features": {"pages": PAGES + extra}}).encode()))
                index.everything("all")
                self.assertEqual(sorted(r[1] for r in index.listed("all")), ids)
                index.sample("t", "main", 4, "a.0", "a.1", "a.2", "a.3", "a.4")
                index.stretches("t", 3)
                index.read("t", 0, 2)
                with self.assertRaises(SystemExit):  # a part is still missing
                    index.sort("t", 0, 2)
                index.read("t", 1, 2)
                for k in range(3):
                    index.sort("t", k, 2)
                index.finish("t")
                con = duckdb.connect()
                got = con.execute("SELECT word, vol, %s FROM read_parquet('t/postings/*.parquet')" % ", ".join(COUNTS)).fetchall()
                words = con.execute("SELECT word, volumes, records FROM read_parquet('t/words/*.parquet') ORDER BY 1").fetchall()
                order = [con.execute("SELECT word, vol FROM read_parquet('t/postings/%03d.parquet')" % k).fetchall() for k in range(3)]
            finally:
                os.chdir(home)
                files.CACHE = cache
        for vol in range(1, 6):
            self.assertEqual({r[0]: r[2:] for r in got if r[1] == vol and r[0] in ANSWERS}, ANSWERS)
        self.assertEqual(sum(r[0] == "zoo" for r in got), 4)
        self.assertEqual(len(got), 30)
        self.assertEqual(words, [(w, 5, 4) for w in sorted(ANSWERS)])
        self.assertTrue(all(order))
        self.assertEqual(sum(order, []), sorted(sum(order, [])))


@unittest.skipIf(duckdb is None, "needs the container")
class Table(unittest.TestCase):
    def test_build(self):
        import files
        for htid in ("mdp.39015012364504", "uc2.ark:/13960/t06w98118", "miun.aca6149.0005.001"):
            self.assertEqual(volumes.stub(htid), files.stub(htid))

        def line(htid, bib, year, label="", imprint="", form="BK", lang="eng"):
            f = [""] * 26
            f[0], f[3], f[4], f[11], f[12], f[16], f[18], f[19], f[25] = htid, bib, label, 'A "title', imprint, year, lang, form, "Me"
            return "\t".join(f) + "\n"

        home = os.getcwd()
        with tempfile.TemporaryDirectory() as tmp:
            os.chdir(tmp)
            try:
                for d in ("order", "state"):
                    os.mkdir(d)
                lines = [line("a.%d" % y, "r1", "1854", str(y), "1854") for y in (1937, 1947, 1957)] + [
                    line("a.1", "r2", "1900", "", "1900"), line("a.2", "r3", "1900", "1900", "", "SE"), line("a.3", "r4", "1900"),
                    line("a.4", "r5", "1900", lang="fre"), line("a.5", "r6", "9999")]
                with gzip.open("catalogue.txt.gz", "wt") as f:
                    f.writelines(lines)
                with gzip.open("order/1850.tsv.gz", "wt") as f:
                    f.write("rank\tturn\tbib\thtid\n1\t1\tr1\ta.1957\n1\t2\tr1\ta.1937\n1\t3\tr1\ta.1947\n")
                with gzip.open("order/1900.tsv.gz", "wt") as f:
                    f.write("rank\tturn\tbib\thtid\n1\t1\tr2\ta.1\n")
                Path("release.txt").write_text("".join(files.stub(h) + "\n" for h in ("a.1937", "a.1947", "a.1957", "a.1", "a.2")))
                volumes.main()
                got = duckdb.connect().execute("SELECT vol, htid, part, serial_type, best_year, order_decade, turn, title "
                                               "FROM read_parquet('volumes.parquet') ORDER BY vol").fetchall()
            finally:
                os.chdir(home)
        self.assertEqual([r[:7] for r in got], [
            (1, "a.1957", "main", "repeating set", 1957, 1850, 1), (2, "a.1937", "main", "repeating set", 1937, 1850, 2),
            (3, "a.1947", "main", "repeating set", 1947, 1850, 3), (4, "a.1", "main", "book", 1900, 1900, 1),
            (5, "a.2", "supplement", "serial", 1900, None, None), (6, "a.3", "not in release", "book", 1900, None, None)])
        self.assertEqual(got[0][7], 'A "title')


if __name__ == "__main__":
    unittest.main()
