"""Count every word in one volume. No packages needed.

A word is a token in lower case. Counts use the body text of pages in the index's language, as in authority/scan.py. A usable page also has
at least three sentences. language.py says which grammar tags are nouns, adjectives and verbs. In English, plural names (NNPS, such as
"Authoritarians") are left out of the nouns, as in the scan and the finished studies, but still count towards match_pages and usable_pages.

In French and German, old and joined letters are written out before anything is counted, so that a page with two spellings counts once.
old_s is the number of occurrences printed with a long s that the scan kept.
"""
import re

import language
from language import ADJECTIVE, LOWER_NOUN, NOUN, OLD_S, VERB, folded

COUNTS = tuple(language.LANGUAGE.counts)
TAGS, FOLDS, PAGE_LANGUAGE, PAGES = language.LANGUAGE.tags, language.LANGUAGE.fold, language.CODE, language.LANGUAGE.pages
YEAR = re.compile(r"(?:1[5-9]\d\d|20[01]\d)$")
WIDTH = 4 * len(COUNTS)  # bytes
OCCURRENCES = 32 * COUNTS.index("occurrences")
OLD = 32 * COUNTS.index("old_s") if FOLDS else None
FACTS = ("pages", PAGES, "usable_pages", "year_pages", "late_year_pages", "near_year_pages", "between_year_pages",
         "front_year", "front_catalogue", "blank_pages", "unknown_pages")
FRONT = 14  # the title page and its back are nearly always among these pages
ROMAN = re.compile(r"m(?:cm|cd|d?c{0,4})(?:xc|xl|l?x{0,4})(?:ix|iv|v?i{0,4})$")
NUMERALS = dict(i=1, v=5, x=10, l=50, c=100, d=500, m=1000)


def _step(usable, found):
    """What one page adds. The counts share one large integer, 32 bits each, which is much quicker than separate additions."""
    page = {"match_pages": True, "usable_pages": usable, "noun_pages": found & NOUN, "adjective_pages": found & ADJECTIVE,
            "verb_pages": found & VERB, "noun_or_adjective_pages": found & (NOUN | ADJECTIVE), "lower_noun_pages": found & LOWER_NOUN}
    return sum(1 << 32 * i for i, name in enumerate(COUNTS) if page.get(name) and (usable or name == "match_pages"))


STEP = [[_step(usable, found) for found in range(16)] for usable in (False, True)]


def roman(text):
    """A year in Roman numerals, or 0."""
    if len(text) < 4 or not ROMAN.match(text):
        return 0
    values = [NUMERALS[c] for c in text]
    return sum(-a if a < b else a for a, b in zip(values, values[1:] + [0]))


def front_years(pages):
    """Every year printed on the first pages, in any part of the page."""
    found = set()
    for page in pages[:FRONT]:
        for part in ("header", "body", "footer"):
            for token in (page.get(part) or {}).get("tokenPosCount") or {}:
                token = token.strip(".,;:()[]\"'").lower()
                found.add(int(token) if len(token) == 4 and YEAR.match(token) else roman(token))
    return found


def on_front(year, found):
    """2 if the year is on the first pages, 1 if only the year before or after is, otherwise 0."""
    return 2 if year in found else int(year - 1 in found or year + 1 in found)


def count(book, year, catalogue=None):
    """(facts about the volume, {word: packed counts}). `year` is the volume's best year and `catalogue` the catalogue's.

    Years on the first pages, and pages that mention a year within two of `year` or between the dates, show which date fits the text.
    """
    catalogue = year if catalogue is None else catalogue
    pages = book["features"]["pages"]
    ours = usable = year_pages = late_pages = near = between = blank = unknown = 0
    total = {}
    for page in pages:
        tokens = (page.get("body") or {}).get("tokenPosCount") or {}
        years = [int(t) for t in tokens if len(t) == 4 and t != "2000" and YEAR.match(t)]
        if years:
            year_pages += 1
            late_pages += max(years) > year + 15
            near += any(abs(y - year) <= 2 for y in years)
            between += any(catalogue + 5 < y <= year + 1 for y in years)
        found_language = page.get("calculatedLanguage")
        if not tokens:
            blank += 1
        elif found_language is None:
            unknown += 1
        if found_language != PAGE_LANGUAGE:
            continue
        ours += 1
        good = int(page.get("sentenceCount") or 0) >= 3
        usable += good
        step, seen = STEP[good], {}
        for token, tags in tokens.items():
            word = lower = token.lower()
            found = times = 0
            for tag, n in tags.items():
                if n > 0:
                    times += n
                    found |= TAGS.get(tag, 0)
            if found & NOUN and token == lower:
                found |= LOWER_NOUN
            add = times << OCCURRENCES
            if FOLDS and not lower.isascii():
                word = folded(lower)
                if any(c in lower for c in OLD_S):
                    add += times << OLD
            if word in seen:
                seen[word] |= found
                total[word] += add
            else:
                seen[word] = found
                total[word] = total.get(word, 0) + add
        for word, found in seen.items():
            total[word] += step[found]
    front = front_years(pages)
    return dict(zip(FACTS, (len(pages), ours, usable, year_pages, late_pages, near, between, on_front(year, front),
                            on_front(catalogue, front), blank, unknown))), total
