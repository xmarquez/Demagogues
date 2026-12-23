"""Work out the likeliest year for a volume from its catalogue year, volume label and imprint. No packages needed.

The label is the catalogue's volume description, such as "v.46 1965" or "1943-1945". The rules and the evidence for them are in
notes/CORPUS_INDEX_PLAN.md.
"""
import re

LATEST = 2022  # the catalogue is from January 2023
YEAR = re.compile(r"(?<!\d)(?:1[5-9]\d\d|20[012]\d)(?!\d)")
# "1968-72", "1904-5", "1999/00". A second number of four digits is found by YEAR itself.
SHORT = re.compile(r"(?<!\d)(1[5-9]\d\d|20[012]\d)\s?[-/]\s?(\d\d?)(?!\d)")
# Volume, issue, part and page numbers, which can look like years: "no.2016-2019", "v.4pp.1643-1949".
NUMBERED = re.compile(r"(?<![a-z])(?:vols?|v|nos?|nr|pp?|pg|pts?|bd|ser|reel|ch|sec|items?)\.?\s?(\d+)"
                      r"((?:\s?[-/,&]\s?\d+)*)", re.I)
# "2000-2999": a range that runs past any possible year holds page or item numbers.
PAGES = re.compile(r"(?<!\d)\d{4}\s?-\s?(\d{4,})(?!\d)")
OPEN = re.compile(r"\d{4}\??\]?\s?-\s*(?:\D*)$")  # "1851-": still being published when catalogued


def plausible(text):
    return YEAR.fullmatch(text) is not None


def _drop_numbers(match):
    if plausible(match.group(1)):
        return " "
    # In "NO3-1982NO3" the year is real, so keep plausible years that follow an ordinary number.
    return " " + " ".join(n for n in re.findall(r"\d+", match.group(2)) if plausible(n)) + " "


def _years(text):
    text = PAGES.sub(lambda m: m.group() if plausible(m.group(1)) else " ", text)
    years = [int(y) for y in YEAR.findall(text)]
    for start, end in SHORT.findall(text):
        year = int(start[:-len(end)] + end)
        if year < int(start) and len(end) == 2 and start[2:] >= "90" and end <= "10":
            year += 100
        if year >= int(start):
            years.append(year)
    years = [y for y in years if y <= LATEST]
    return (min(years), max(years)) if years else (None, None)


def label_years(label):
    """First and last year in a volume label, or (None, None)."""
    return _years(NUMBERED.sub(_drop_numbers, label))


def imprint_years(imprint):
    """First and last year in an imprint, or (None, None)."""
    return _years(imprint)


def is_open(imprint):
    return OPEN.search(imprint) is not None


def best_year(rights, serial, label, imprint, still_open=False):
    """(year, source, confidence, flag). `label` and `imprint` are (first, last) pairs of years or None.

    - A book can't have been printed before the latest issue in its label, or before its imprint.
    - Serials keep the catalogue year, which HathiTrust already takes from the label. An imprint later than that can mean a
      reprint, or only that the library described a later publisher, so confidence is low. It is also low when the label has
      no year, because the catalogue year is then often the one in which the serial began.
    - A set printed over several years is often dated by its last volume. If a book's label gives an earlier year in that span, use
      it. In a test on 104 such volumes, the year printed most often in the text matched the label in 82 and the catalogue in none.
    """
    first, last = label
    printed, printed_last = imprint
    if not serial and last and (first > rights or last > rights + 1):
        return last, "label", "high" if first > rights else "medium", "label later"
    agrees = last is not None and first - 1 <= rights <= last + 1
    if printed and printed > rights:
        if serial:
            return rights, "catalogue", "low", "imprint later"
        return printed, "imprint", "medium" if printed == printed_last and not agrees else "low", "imprint later"
    if last is not None and not agrees:
        if not serial and printed and printed <= last:
            return last, "label", "medium", "label earlier"
        # A document or reprint published some time after the year it covers.
        return rights, "catalogue", "medium" if serial else "low", "label earlier"
    if serial and last is None:
        return rights, "catalogue", "low", "serial with no year in its label"
    if agrees or printed == printed_last == rights and not still_open:
        return rights, "catalogue", "high", ""
    if printed and (printed <= rights <= printed_last or serial or still_open):
        return rights, "catalogue", "medium", ""
    return rights, "catalogue", "low", "nothing to check it against" if printed is None else "imprint earlier"
