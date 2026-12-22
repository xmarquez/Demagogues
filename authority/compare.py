"""Do the pages used for fitting agree with the scan? Run in the corpus container after the extract stage: compare.py

For every chosen volume, compare the usable pages and positive pages with the scan, which counted them with other code.
"Authoritarian" is positive as an adjective or a noun and the scan has the two separately, so it gets a range.
"""
import sys

import duckdb

con = duckdb.connect()
con.execute("SET threads=4")
con.execute("SET memory_limit='8GB'")
con.execute("CREATE TABLE used AS SELECT regexp_extract(filename, 'results/([a-z]+)-', 1) AS word, htid, eligible, positive FROM "
            "read_csv('results/authorit*/results/shard-*.tsv', delim='\t', header=false, quote='', filename=true, "
            "names=['htid','eligible','positive','emitted'], types={'htid':'VARCHAR','eligible':'INT','positive':'INT','emitted':'INT'})")
scans = ["../authority-20261222/scan/96/*.tsv", "../english-scan-20261222/scan/480/*.tsv"]
con.execute("CREATE TABLE s AS SELECT * FROM read_csv(%s, delim='\t', header=true, all_varchar=true, quote='') "
            "WHERE htid IN (SELECT htid FROM used)" % scans)
chosen = con.execute("SELECT count(*) FROM read_csv('design/authorit*/draw.tsv', delim='\t', header=true, all_varchar=true, quote='')").fetchone()[0]
rows = con.execute("SELECT count(*) FROM used").fetchone()[0]
bad = chosen != rows
print("chosen volumes", chosen, "read", rows)
for word in ("authority", "authoritarian", "authoritarianism"):
    low = high = "%s_noun::INT" % word
    if word == "authoritarian":
        low, high = "greatest({0}_noun::INT, {0}_adjective::INT)".format(word), "{0}_noun::INT + {0}_adjective::INT".format(word)
    n, matched, pages, wrong, wrong_pages = con.execute(
        "SELECT count(*), count(s.htid), sum(positive), count(*) FILTER (positive < {0} OR positive > {1}), count(*) FILTER (eligible != usable::INT) "
        "FROM used LEFT JOIN s USING (htid) WHERE word = '{2}'".format(low, high, word)).fetchone()
    print(word, "volumes", n, "in the scan", matched, "positive pages", pages, "| different positives", wrong, "| different usable pages", wrong_pages)
    bad = bad or n != matched or wrong or wrong_pages
print("FAILED" if bad else "PASSED")
sys.exit(bool(bad))
