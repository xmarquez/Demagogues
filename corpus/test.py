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
    import search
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


@unittest.skipIf(duckdb is None, "needs the container")
class LongS(unittest.TestCase):
    def test_forms(self):
        self.assertEqual(search.long_s_forms("democracy"), [])
        self.assertEqual(search.long_s_forms("laws"), [])  # a last s was never long
        self.assertEqual(sorted(search.long_s_forms("sins")), ["fins", "\u017fins"])
        forms = search.long_s_forms("despotism")
        self.assertEqual(len(forms), 8)
        self.assertLessEqual({"defpotifm", "de\u017fpoti\u017fm", "defpotism"}, set(forms))
        self.assertRaises(SystemExit, search.long_s_forms, "s" * 9)

    def tiny(self, volumes_, rows):
        """Make a small index in the current folder. volumes_: (vol, year, record, random key). rows: (word, vol, pages, occurrences)."""
        import pyarrow as pa
        import pyarrow.parquet as pq
        os.makedirs("tiny/postings")
        Path("tiny/cuts.json").write_text('["m"]')
        for k, some in enumerate(([r for r in rows if r[0] < "m"], [r for r in rows if r[0] >= "m"])):
            table = {"word": pa.array([r[0] for r in some], pa.string()), "vol": pa.array([r[1] for r in some], pa.int32())}
            table.update({c: pa.array([r[3 if c == "occurrences" else 2] for r in some], pa.int32()) for c in COUNTS})
            pq.write_table(pa.table(table), "tiny/postings/%03d.parquet" % k)
        same = lambda x: [x] * len(volumes_)
        pq.write_table(pa.table({
            "vol": pa.array([v[0] for v in volumes_], pa.int32()), "best_year": [v[1] for v in volumes_], "htid": ["a.%d" % v[0] for v in volumes_],
            "bib": [v[2] for v in volumes_], "status": same("read"), "part": same("main"), "serial_type": same("book"),
            "date_confidence": same("high"), "date_flag": same(""), "random_key": [v[3] for v in volumes_], "words": same(1000000),
            "english_pages": same(10), "usable_pages": same(8), "late_year_pages": same(0), "year_pages": same(0), "rights_year": same(1),
            "title": same("T"), "author": same("A"), "imprint": same(""), "label": same("")}), "tiny/volumes.parquet")

    def setUp(self):
        folder, home, run = tempfile.TemporaryDirectory(), os.getcwd(), search.RUN
        os.chdir(folder.name)
        search.RUN = "tiny"
        self.addCleanup(folder.cleanup)
        self.addCleanup(setattr, search, "RUN", run)
        self.addCleanup(os.chdir, home)

    def ask(self, kind, words, **more):
        con = duckdb.connect()
        request = dict(words=words if isinstance(words, list) else [words], **more)
        search.chosen(con, request)
        got = getattr(search, kind)(con, dict(request, every=5000) if kind == "history" else request)
        names = [d[0] for d in got.description]
        return [dict(zip(names, r)) for r in got.fetchall()]

    def found(self, words, **more):
        return [(int(r["htid"][2:]), r["occurrences"]) for r in self.ask("books", words, **more)]

    def test_search(self):
        # 1 and 2 are old, 3 is after the cut-off, 4 is modern.
        self.tiny([(1, 1750, "r1", 1), (2, 1819, "r2", 2), (3, 1820, "r3", 3), (4, 1950, "r4", 4)], [
            ("wise", 1, 2, 5), ("wife", 1, 3, 9), ("wi\u017fe", 1, 9, 4), ("wi\u017fe", 2, 1, 1), ("wi\u017fe", 3, 1, 1), ("wise", 4, 1, 30),
            ("wife", 4, 1, 90), ("de\u017fpotifm", 1, 1, 2), ("defpotifm", 2, 1, 3), ("defpotifm", 3, 1, 7), ("despotism", 4, 1, 50)])
        self.assertEqual(self.found("wise", long_s=True), [(1, 9), (2, 1), (4, 30)])  # not wife, and not 1820
        first = self.ask("books", "wise", long_s=True)[0]
        self.assertEqual((first["match_pages"], first["usable_pages"]), (10, 8))  # 2 + 9 pages in a book of 10
        total = self.ask("history", "wise", long_s=True)[0]
        self.assertEqual((total["volumes"], total["occurrences"], total["all_volumes"]), (3, 40, 4))
        self.assertEqual(self.found("wise"), [(1, 5), (4, 30)])
        self.assertEqual(self.ask("history", "wise")[0]["occurrences"], 35)
        self.assertEqual(self.found("despotism", long_s=True), [(1, 2), (2, 3), (4, 50)])
        self.assertEqual([r["htid"] for r in self.ask("books", ["wise", "despotism"], long_s=True)], ["a.1", "a.2", "a.4"])
        self.assertEqual([r["occurrences"] for r in self.ask("history", ["wise", "despotism"], long_s=True)], [40, 55])

    def test_misread_real_words(self):
        # An old forest can be read as fore\u017ft or foreft. Neither is sorest, whichever word is asked for first.
        self.tiny([(1, 1750, "r1", 1), (2, 1950, "r2", 2)], [
            ("sorest", 1, 1, 1), ("\u017fore\u017ft", 1, 1, 2), ("forest", 1, 1, 4), ("fore\u017ft", 1, 1, 8), ("foreft", 1, 1, 16), ("soreft", 1, 1, 32),
            ("forest", 2, 1, 90), ("sorest", 2, 1, 9)])
        self.assertEqual(self.found("sorest", long_s=True), [(1, 35), (2, 9)])
        self.assertEqual(self.found("forest", long_s=True), [(1, 28), (2, 90)])
        for words in (["sorest", "forest"], ["forest", "sorest"]):
            got = {r["word"]: r["occurrences"] for r in self.ask("history", words, long_s=True)}
            self.assertEqual(got, {"sorest": 44, "forest": 118})

    def test_rare_words_asked_together(self):
        # Neither word is modern, so only asking for both shows that they are different words.
        self.tiny([(1, 1750, "r1", 1)], [("sables", 1, 1, 1), ("fables", 1, 1, 2), ("sasto", 1, 1, 1), ("fasto", 1, 1, 2), ("fafto", 1, 1, 4)])
        for words in (["sasto", "fasto"], ["fasto", "sasto"]):
            got = {r["word"]: r["occurrences"] for r in self.ask("history", words, long_s=True)}
            self.assertEqual(got, {"sasto": 1, "fasto": 6})

    def test_nothing_asked_for(self):
        self.tiny([(i, 1900, "r%d" % i, i) for i in range(1, 6)], [("liberty", i, 1, 1) for i in range(1, 6)])
        self.assertEqual(len(self.found("liberty")), 5)
        self.assertEqual(len(self.found("liberty", within=None, limit=None)), 5)
        self.assertEqual(self.found("liberty", within=[]), [])  # an empty list is not the same as no list
        self.assertEqual(self.ask("history", "liberty", within=[]), [])
        self.assertEqual(self.found("liberty", within=[], long_s=True), [])
        self.assertEqual(self.found("liberty", within=["a.2", "a.4"]), [(2, 1), (4, 1)])
        self.assertEqual(self.found("liberty", limit=0), [])
        self.assertEqual(len(self.found("liberty", limit=2)), 2)
        self.assertRaises(SystemExit, self.found, "liberty", limit=-1)

    def test_date_fixes(self):
        # Volume 1 is labelled 1841, but its text is older. The tiny index gives every volume the catalogue year 1.
        self.tiny([(1, 1841, "r1", 1), (2, 1841, "r2", 2), (3, 1900, "r3", 3)],
                  [("despotism", 1, 1, 1), ("defpotifm", 1, 1, 6), ("despotism", 2, 1, 1), ("defpotifm", 2, 1, 6), ("despotism", 3, 1, 1)])
        self.addCleanup(setattr, search, "FIXES", search.FIXES)
        search.FIXES = Path("fixes.csv")
        # A fix applies only while the index still has the label's year, so volume 3 is left alone.
        search.FIXES.write_text('htid,catalogue_year,label_year,label\na.1,1,1841,"v. 1, (1841)"\na.3,1,1841,x\n', encoding="utf-8")
        got = {r["htid"]: r for r in self.ask("books", "despotism")}
        self.assertEqual({h: (r["year"], r["date_confidence"]) for h, r in got.items()}, {"a.1": (1, "low"), "a.2": (1841, "high"), "a.3": (1900, "high")})
        self.assertIn("not supported", got["a.1"]["date_warning"])
        self.assertEqual(got["a.2"]["date_warning"], "")
        self.assertEqual(self.found("despotism", **{"from": 1700}), [(2, 1), (3, 1)])
        self.assertEqual(self.found("despotism", to=1700), [(1, 1)])
        self.assertEqual(self.found("despotism", min_date_confidence="medium"), [(2, 1), (3, 1)])
        self.assertEqual(self.found("despotism", long_s=True), [(1, 7), (2, 1), (3, 1)])  # misread spellings count once it is dated early
        self.assertEqual([r["volumes"] for r in self.ask("history", "despotism")], [3])

    def test_real_date_fixes(self):
        import csv
        with open(search.FIXES, encoding="utf-8", newline="") as f:
            rows = list(csv.DictReader(f))
        self.assertEqual(len({r["htid"] for r in rows}), len(rows))
        self.assertTrue(rows and all(int(r["label_year"]) - int(r["catalogue_year"]) > 15 for r in rows))

    def test_random(self):
        # One set of 60 volumes and 40 single ones. The set has the lowest record key, so it used to fill every small sample.
        self.tiny([(i, 1900, "set" if i <= 60 else "r%d" % i, 1 if i <= 60 else i) for i in range(1, 101)], [("liberty", i, 1, 1) for i in range(1, 101)])
        sample = self.ask("books", "liberty", order="random", limit=50)
        inside = sum(r["record"] == "set" for r in sample)
        self.assertEqual(len({r["htid"] for r in sample}), 50)
        self.assertTrue(20 <= inside <= 40, inside)  # 30 expected
        self.assertEqual(sample, self.ask("books", "liberty", order="random", limit=50))  # the same every time
        self.assertEqual(sample[:10], self.ask("books", "liberty", order="random", limit=10))
        whole = self.ask("books", "liberty", order="records", limit=3)
        self.assertEqual(len(whole), 62)  # three records: the set, uncut, and two single volumes
        self.assertEqual(len({r["record"] for r in whole}), 3)
        self.assertEqual(self.ask("books", "liberty", order="records", limit=0), [])
        self.assertEqual(len(self.ask("books", "liberty", order="records")), 100)


if __name__ == "__main__":
    unittest.main()
