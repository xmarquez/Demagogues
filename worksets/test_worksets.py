"""Local-only tests of export validation, file integrity and no-clobber writes."""
import bz2
import gzip
import json
import os
from pathlib import Path
import tempfile
import unittest
import catalog
import collect
import files
import sync

class WorksetTest(unittest.TestCase):
    def setUp(self):
        self.old = os.getcwd()
        self.tmp = tempfile.TemporaryDirectory()
        os.chdir(self.tmp.name)
        for d in ("raw","seed","lists","ef"):
            Path(d).mkdir()

    def tearDown(self):
        os.chdir(self.old)
        self.tmp.cleanup()

    def test_export(self):
        term = "suffrage"
        row = {"volumeid_s":"abc.1","count(*)":3}
        end = {"EOF":True}
        f = Path("seed/suffrage-1830s.json")
        for docs in ([row],[row,row,end],[row,dict(end,EXCEPTION="partial")]):
            f.write_text(json.dumps({"result-set":{"docs":docs}}))
            with self.assertRaises(ValueError):
                collect.collect(term,1830)
            self.assertFalse(Path("raw/suffrage-1830.tsv.gz").exists())
        f.write_text(json.dumps({"result-set":{"docs":[row,end]}}))
        collect.collect(term,1830)
        self.assertEqual(sync.prepare(term,1830,{b"abc.1"},set()),(1,set(),[b"abc.1"]))
        self.assertEqual(sync.prepare(term,1830,set(),set()),(1,set(),[]))
        self.assertEqual(sync.prepare(term,1830,{b"abc.1"},{files.stub("abc.1").encode()}),
                         (1,{b"abc.1"},[]))

    def test_gates(self):
        fields = [b""]*19
        fields[12],fields[16],fields[18] = b"Boston 1832",b"1834",b"eng"
        self.assertEqual(catalog.period(fields),1830)
        fields[12]=b"London 1836"
        self.assertIsNone(catalog.period(fields))
        fields[12]=b"n.d."
        self.assertIsNone(catalog.period(fields))

    def test_publication(self):
        self.assertEqual(files.stub("miun.abj7655.0004.001"),"miun/a750,1/miun.abj7655,0004,001.json.bz2")
        with self.assertRaises(ValueError):
            files.stub("../bad.name")
        f = Path("example")
        f.write_bytes(bz2.compress(b'{"htid":"abc.123"}'))
        self.assertEqual(len(files.validate(f,"abc.123")),64)
        with self.assertRaises(ValueError):
            files.validate(f,"abc.456")
        self.assertTrue(files.publish(f,"abc.123",Path("ef")))
        self.assertFalse(files.publish(f,"abc.123",Path("ef")))
        f.write_bytes(f.read_bytes()[:-8])
        with self.assertRaises((OSError,EOFError)):
            files.validate(f,"abc.123")
        with self.assertRaises(ValueError):
            files.publish(f,"abc.123",Path("ef"))
        self.assertEqual(bz2.decompress((Path("ef")/files.stub("abc.123")).read_bytes()),b'{"htid":"abc.123"}')

if __name__=="__main__":
    unittest.main()
