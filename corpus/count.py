"""Count every word in one volume. No packages needed.

A word is a token in lower case. Counts use the body text of English pages, as in authority/scan.py. A usable page also has at
least three sentences. Nouns are tagged NN, NNP or NNS: plural names (NNPS, such as "Authoritarians") are left out, as in the scan
and the finished studies, but still count towards match_pages and usable_pages.
"""
import re

COUNTS = ("match_pages", "usable_pages", "noun_pages", "adjective_pages", "verb_pages", "noun_or_adjective_pages",
          "lower_noun_pages", "occurrences")
NOUN, ADJECTIVE, VERB, LOWER_NOUN = 1, 2, 4, 8
TAGS = dict.fromkeys(("NN", "NNP", "NNS"), NOUN)
TAGS.update(dict.fromkeys(("JJ", "JJR", "JJS"), ADJECTIVE))
TAGS.update(dict.fromkeys(("VB", "VBD", "VBG", "VBN", "VBP", "VBZ"), VERB))
YEAR = re.compile(r"(?:1[5-9]\d\d|20[01]\d)$")
WIDTH = 4 * len(COUNTS)  # bytes
OCCURRENCES = 32 * COUNTS.index("occurrences")


def _step(usable, found):
    """What one page adds. The eight counts share one large integer, 32 bits each, which is much quicker than eight additions."""
    page = (True, usable, found & NOUN, found & ADJECTIVE, found & VERB, found & (NOUN | ADJECTIVE), found & LOWER_NOUN)
    return sum(1 << 32 * i for i, yes in enumerate(page) if yes and (usable or i == 0))


STEP = [[_step(usable, found) for found in range(16)] for usable in (False, True)]


def count(book, year):
    """(facts about the volume, {word: packed counts}). `year` is the volume's best year."""
    pages = book["features"]["pages"]
    english = usable = year_pages = late_pages = 0
    total = {}
    for page in pages:
        tokens = (page.get("body") or {}).get("tokenPosCount") or {}
        years = [int(t) for t in tokens if len(t) == 4 and t != "2000" and YEAR.match(t)]
        if years:
            year_pages += 1
            late_pages += max(years) > year + 15
        if page.get("calculatedLanguage") != "en":
            continue
        english += 1
        good = int(page.get("sentenceCount") or 0) >= 3
        usable += good
        step, seen = STEP[good], {}
        for token, tags in tokens.items():
            word = token.lower()
            found = times = 0
            for tag, n in tags.items():
                if n > 0:
                    times += n
                    found |= TAGS.get(tag, 0)
            if found & NOUN and token == word:
                found |= LOWER_NOUN
            if word in seen:
                seen[word] |= found
                total[word] += times << OCCURRENCES
            else:
                seen[word] = found
                total[word] = total.get(word, 0) + (times << OCCURRENCES)
        for word, found in seen.items():
            total[word] += step[found]
    return {"pages": len(pages), "english_pages": english, "usable_pages": usable, "year_pages": year_pages,
            "late_year_pages": late_pages}, total
