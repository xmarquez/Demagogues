"""What differs between the English, French and German indexes. CORPUS_LANGUAGE chooses one: en (the default), fr or de.

job.sh and array.sh set it from a file called LANGUAGE in the run folder. The evidence for the French and German choices is in
notes/CORPUS_INDEX_PLAN.md.
"""
import os
from types import SimpleNamespace

NOUN, ADJECTIVE, VERB, LOWER_NOUN = 1, 2, 4, 8
# The printed long s is always an s. OCR also keeps joined letters such as fi as one character, and hyphens that only show at a line end.
OLD_S = "\u017f\ufb05"
FOLD = {ord(a): b for a, b in {"\u017f": "s", "\ufb00": "ff", "\ufb01": "fi", "\ufb02": "fl", "\ufb03": "ffi", "\ufb04": "ffl",
                               "\ufb05": "st", "\ufb06": "st", "\u00ad": ""}.items()}
PAGES = ["match_pages", "usable_pages", "noun_pages", "adjective_pages", "verb_pages", "noun_or_adjective_pages"]


def _tags(noun, adjective, verb):
    return {**dict.fromkeys(noun.split(), NOUN), **dict.fromkeys(adjective.split(), ADJECTIVE), **dict.fromkeys(verb.split(), VERB)}


LANGUAGES = {
    # Frozen: these are the rules of the finished English index. Spellings are counted as they stand, and NNPS is left out, as in the scans.
    "en": SimpleNamespace(catalogue="eng", fold=False, pages="english_pages", counts=PAGES + ["lower_noun_pages", "occurrences"],
                          tags=_tags("NN NNP NNS", "JJ JJR JJS", "VB VBD VBG VBN VBP VBZ")),
    # N is a noun the tagger could not place as common (NC) or proper (NPP).
    "fr": SimpleNamespace(catalogue="fre", fold=True, pages="language_pages", counts=PAGES + ["lower_noun_pages", "occurrences", "old_s"],
                          tags=_tags("NC NPP N", "ADJ", "V VINF VPP VPR VS VIMP")),
    # Every German noun has a capital, so there are no lower-case noun pages. Modal verbs are included, unlike English.
    "de": SimpleNamespace(catalogue="ger", fold=True, pages="language_pages", counts=PAGES + ["occurrences", "old_s"],
                          tags=_tags("NN NE", "ADJA ADJD", "VVFIN VVINF VVPP VVIZU VVIMP VAFIN VAINF VAPP VAIMP VMFIN VMINF VMPP")),
}
CODE = os.environ.get("CORPUS_LANGUAGE", "en")
LANGUAGE = LANGUAGES[CODE]


def folded(word):
    """A lower-case word with old letters and joined letters written out. A lone hidden hyphen stays as it is."""
    return word if word.isascii() else word.translate(FOLD) or word
