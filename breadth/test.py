"""Synthetic checks of page labels and page choice. Run from the project root: py -B breadth/test.py"""
import pages

TAGS = {"NN": 1, "NNP": 1, "JJ": 2}
body = {"Democracy": {"NNP": 1}, "democratic": {"JJ": 2}, "free": {"JJ": 1}, "freeman": {"NN": 1}, "Athens": {"NNP": 3}, "athens": {"NN": 1},
        "42": {"CD": 2}, "of": {"IN": 5}, "liberty": {"JJ": 1}, "caf\u00e9": {"NN": 1}}
d = pages.describe(body, TAGS, 1)
assert d["words"] == {"freeman": 1, "athens": 4} and d["mask"] == 1 and not d["lower"], d
assert pages.describe({"democracy": {"NN": 1}}, TAGS, 1)["lower"]


def page(seq, noun=None, words=150, sentences=9, language="en"):
    tokens = {"filler": {"NN": words}}
    if noun:
        tokens[noun] = {"NN": 1}
    return dict(seq="%08d" % seq, calculatedLanguage=language, sentenceCount=sentences, body=dict(tokenPosCount=tokens))


book = {"features": {"pages": [page(i, "democracy") for i in range(1, 8)] + [page(8, "liberty"), page(9, "democracy", words=10)]
                     + [page(i) for i in range(10, 13)] + [page(13, "democracy", sentences=2), page(14, "democracy", language="fr")]}}
chosen, before, after = pages.choose(book, "x", TAGS, 1, "democracy")
assert before == [8, 1, 0, 3] and after == [7, 1, 0, 3], (before, after)
assert sum(p["rank"][0] > 0 for p in chosen) == 4 and {p["seq"] for p in chosen if p["rank"][3]} == {10, 11, 12}
assert not any(p["seq"] == 8 for p in chosen) and any(p["seq"] == 8 for p in pages.choose(book, "x", TAGS, 1, "shared")[0])
assert chosen == pages.choose(book, "x", TAGS, 1, "democracy")[0]
print("Page labels, hidden words, length rule and random choice: all checks passed")
