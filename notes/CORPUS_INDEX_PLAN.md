# Plan: a searchable index of the whole corpus

Drafted 22 December 2026. Revised 23 December to handle serials and dates, and after a review by Astra. Steps 1 and 2
were done on 23 December: see [corpus/README.md](../corpus/README.md) for the table of volumes and the results of its date checks. The trial
(step 3) was run the same day and [passed](../corpus/README.md#trial-of-the-word-index). **Its measurements replace the guesses under
"Size and time" below.** The full build
(steps 4 to 6) [finished on 24 December](../corpus/README.md#the-full-build) and passed its checks. The [search functions](../corpus/README.md#searching-it)
(step 7) followed the same day.

## What it is for

HTRC's search told us which books contain a word. It is down, and HTRC is closing. The scan that replaces it covers only eight
words, and any other word would mean reading all 6.8 million files again, which takes most of a night. An index does that
reading once, for every word. It would answer:

- Which books contain *despotism*, and on how many pages? This gives a workset for any word.
- In what share of books does a word appear each year, with or without serials? What is its earliest recorded use?
- Is a word spreading to more books, or used more heavily in the same few?
- Which books contain both *authority* and *liberty*? Which do so on the same page? (The second takes an extra step.)
- Which books are probably misdated?

**What it can't do.** The files count words page by page, without their order. So there are no phrase searches and no text
snippets, and the index can't show which sense of a word was meant. HathiTrust's own full-text search is still the place to
check a phrase or read a passage.

## Recommended design

**Parquet files searched with DuckDB, not Solr.** Parquet is a compressed table format, and DuckDB is a small program that
searches such files from R or Python. There is no server to keep running.

| Table | One row for each | Main columns |
|---|---|---|
| `volumes` | volume | short number, HathiTrust ID, catalogue record, title, author, place, language, page and word counts, and the [date](#dates), [serial](#serials) and sampling columns below |
| `postings` | word and volume | the counts below |
| `words` | word found in five or more volumes | number of volumes, records, pages and occurrences; first and last year |
| `totals` | year, serial type and date confidence | volumes, records, English pages, usable pages and words; missing and damaged volumes separately |
| `manifest` | build | version, date, code version, file release, catalogue, counting rules, and how many volumes were read, missing or damaged |

`postings` is the index itself, sorted by word so that a search reads only a small part of it.

**No stored counts by word and year.** They would be fixed to one dating rule and one choice about serials. Join a word's rows to
`volumes` instead, so that changing a date or a filter never means rebuilding the index.

### Counts in `postings`

| Column | Counts |
|---|---|
| `match_pages` | English pages with the word in any capitalisation. This is what HTRC's search matched |
| `usable_pages` | The same, on pages with at least three sentences. The columns below also use only these pages |
| `noun_pages`, `adjective_pages`, `verb_pages` | Pages with the word under each tag |
| `noun_or_adjective_pages` | Pages with either, counted once. Needed for *authoritarian* |
| `lower_noun_pages` | Pages with the word in lower case **and** tagged as a noun. The [influence study](../influence/protocol.md) needs this for *democracy* |
| `occurrences` | Times the word appears on English pages |

Separate counts can't be combined afterwards: a page with *authoritarian* as both noun and adjective would be counted twice, and
lower-case pages and noun pages may be different pages. The definitions otherwise follow [scan.py](../authority/scan.py): body
text, English pages.

### Sampling

Keep the frozen `order_decade`, `rank` and `turn`. Add a fixed random number for each catalogue record that doesn't depend on its
decade. Then any filtered set, such as books only with corrected dates, can be sampled at random without a new frozen order.

### Same-page questions

Don't index every page. Use `postings` to find the books, then open only those files. At the scan's speed, 20,000 books take about
two and a half minutes on 32 CPUs.

## Dates

Finished studies use the catalogue's `rights_date_used`, provided the first year in the imprint is no later
([catalog.py](../worksets/catalog.py)). The old `hathi` project also used the imprint year as a check: it kept the earlier of the
two, and could require them to share a decade or a year (`process_hathi.Rmd`, `metadata_tools.R`).

### What we know about errors

**Your hand-checked sample.** The old project compared 100 eighteenth-century volumes with their title pages.

| | Volumes | Right decade |
|---|---:|---:|
| Pass the current date filter | 82 | 76 (93%) |
| Fail it, so left out | 18 | 10 |

Of the six errors that passed, three have a range of years in the imprint (such as "1733-53"). In five of the six, the true date is
earlier than the catalogue's. This covers the 1700s only.

**The rest of the catalogue,** checked 23 December:

- **Volumes catalogued as serials are dated well.** Where the volume label has a year (1893, or "v.46 1965"), its decade matches the
  catalogue's in 99.6% of cases.
- **Serials catalogued as books are not.** They often get the year the series began. This explains most of the "1850s" hits for
  *authoritarian*, which are 20th-century university catalogues.
- **Label later than the year used:** 17,852 volumes, of which 6,892 are in another decade. That is only 0.1% of the corpus, but
  enough to swamp a rare word in an early decade.
- **The features files add little.** Their own publication year matched the catalogue's in 98% of a test sample, and repeated the error
  in 148 of 159 volumes known to be misdated.

**Years printed in the text** can flag some of the rest. The best simple rule tested was: at least three pages mention a year more than
15 years after the catalogue date, and they are at least 20% of the pages that mention any year.

| Test set | Flagged |
|---|---:|
| Known to be misdated, from the label | 112 of 159 (70%) |
| Known to be right, from the label | 4 of 141 (3%) |
| Ordinary books, truth unknown | 15 of 334 (4%) |

Because so few volumes are misdated, a 3% false alarm rate would mark more right books than wrong ones. Many are number
tables, such as an 18th-century treatise on astronomy. So **the text can flag a volume but must never change its date.**

### What to store

| Column | Meaning |
|---|---|
| `rights_year` | The catalogue year used so far |
| `imprint_first`, `imprint_last` | First and last years in the imprint |
| `label_first`, `label_last` | Years in the volume label, ignoring numbers after "no." or "v." |
| `features_year` | Year given in the features file |
| `late_year_pages`, `year_pages` | Pages mentioning a year more than 15 years later, and pages mentioning any year |
| `best_year`, `date_source` | The year to use, and where it came from |
| `date_confidence` | High, medium or low |
| `date_flag` | Why a date looks suspicious |

**Rule for `best_year`**

As built, after testing. [dates.py](../corpus/dates.py) has the details.

1. For books and repeating sets, use the label year when it is later than `rights_year`. A volume can't have been printed before the issue it contains.
2. For the same, use an *earlier* label year if it falls within the imprint's span. These are sets dated by their last volume. This rule was
   added because the text agreed with the label in 82 of 104 such volumes and with the catalogue in none.
3. For books in the supplement whose imprint is later than `rights_year`, use the imprint.
4. Otherwise keep `rights_year`. Serials always keep it.
5. **High** confidence: the label agrees, or the imprint has one year and it is the same. **Medium**: the year falls within an imprint
   range, or was changed by a rule with less support. **Low**: anything else, including serials whose label has no year.

Hand corrections go in a small separate table with a reason and source, and override the rule. Before relying on it, check 50 changed
dates and 50 text-flagged volumes against page images, spread across centuries.

**Don't redate finished studies.** Report how many of their books would move, and use `best_year` for new worksets.

## Serials

About 19% of the eligible volumes (1.36 million of 7.10 million in the catalogue) are catalogued as serials. Others are catalogued as
books but behave like serials.

| `serial_type` | Rule | Size |
|---|---|---:|
| `serial` | Catalogue format is `SE` | 1,356,000 volumes |
| `repeating set` | Not `SE`, but the record's volumes carry labels from three or more different years | 27,000 volumes in 2,400 records |
| `book` | Everything else, including ordinary multi-volume works | the rest |

`repeating set` catches the university catalogues, but also law reports and collected theses, so it is a warning label rather than a
correction. Keep the catalogue's format and its US government flag as separate columns.

**Suggested default:** every count is shown with and without `serial` and `repeating set`. Serials can matter to results:
in one study, removing 20 of them from 200 test volumes cut a small difference by four-fifths ([SHARED_TURNS.md](../SHARED_TURNS.md)).

## Counting books

A volume isn't a book. Reprints, duplicate copies and multi-volume sets repeat words.

- **Volumes and catalogue records:** always show both, with matching totals.
- **Works:** the influence study groups records by author and title. Add its grouping later as a separate, versioned table.

With `totals`, one search gives four measures that can move differently:

| Measure | Question |
|---|---|
| Share of volumes, or records, with the word | How widely did it circulate? |
| Share of pages | How much discussion was there? |
| Occurrences per million words | How frequent was it? |
| Occurrences per volume that has it | How concentrated was its use? |

## Size and time

*Superseded. The [finished index](../corpus/README.md#the-full-build) is about 320 GB with the supplement, and took about 17 hours to build. The estimates
below were made before the trial.*

Measured on 249 random volumes, weighted by decade. The total file size is from the larger sample in
[HTRC_TRANSFER.md](../HTRC_TRANSFER.md).

| | Average volume | All 6,825,063 |
|---|---:|---:|
| Compressed file | | about 1.17 TB |
| Pages | 321 | 2.2 billion |
| Different words in the volume (rows in `postings`) | 10,500 | 72 billion |
| Different words on each page, added up | 61,000 | 416 billion |

**`postings` is perhaps 150–300 GB**, but that assumes 2–4 bytes a row, which is optimistic with this many columns. Building also needs
temporary space of about the same size. Scratch has about 3 TB free.

**The vocabulary is enormous.** In 800 random volumes, 80% of the 1.8 million different "words" appeared in only one volume, and each
extra volume added about 1,800 more. Most are probably scanning errors. The whole corpus could have billions. That is why
`words` lists only those found in five or more volumes.

**Rare words are still searchable.** They stay in `postings` with everything else, and a search says when a word is too rare to be in
`words`. Nothing is dropped.

**Time:** perhaps 10–20 hours on 64 CPUs, plus a few hours of sorting. The trial replaces all of these guesses.

## Order of work

| Step | What | Go on if |
|---|---|---|
| 0 | Finish the scan and back up the small files | Every volume is scanned or explained |
| 1 | Build `volumes` from the catalogue | The hand checks of dates pass |
| 2 | Set up the tools | DuckDB runs in a cluster job |
| 3 | Trial: the whole process on 10,000 random volumes | It matches the scan, and the projected size fits |
| 4 | Read all the volumes | Every volume is counted, missing or listed as damaged |
| 5 | Sort into the final tables | Row totals match step 4 |
| 6 | Check | All checks below pass |
| 7 | Search functions and a short guide | |

**1. Volumes.** This needs only the catalogue, apart from the text-year columns, so it can start before the rest and is useful alone. First copy
the hand-checked sample to `exports/`. The spreadsheet was deleted, and the only copy found is a saved result in the old project's
`_targets/objects/misclassifiedManualSample`.

**2. Tools.** Rāpoi's own Python (3.6) is too old for DuckDB, and our R container has neither DuckDB nor Arrow. Make a separate small
container. Don't add them to `renv.lock`, which would rebuild the container the pipeline uses.

**3. Trial.** Run every stage in miniature, including the final sort and the searches: about 105 million rows, close to one part
of the real build. Measure:

- final size, and **peak** temporary space;
- vocabulary size at 1,000, 5,000 and 10,000 volumes;
- time, and memory for the largest files. One volume 170 times the average size stopped a scan task that had 2 GB;
- search times for a common word, a rare word and a pair of words.

If the projected total, with temporary space, is over 2 TB, drop columns or simplify before going on.

**4. Read.** Split the volumes into about 480 parts, as in the scan. Each writes one file sorted by word. Finished parts are skipped on a
rerun, damaged volumes are listed, and nothing in the cache is changed.

**5. Sort.** Divide the alphabet into about 256 stretches with similar numbers of rows. One task per stretch collects its rows from every
part. Delete the temporary files only after step 6.

**6. Check**

- The eight scanned words match the scan **exactly** in every volume: matching, noun and adjective pages. The two are counted by
  separate programs.
- The scan can't test the new combined columns. Test them on made-up pages with known answers, such as *Democracy* as a
  noun beside *democracy* as another tag, and *authoritarian* under both tags.
- There are 6,825,063 volumes plus the supplement, less any missing or damaged, with no word and volume pair repeated.
- For 200 random volumes, all counts match a fresh reading of the original file.
- *Authoritarianism* is found in volume 5 of A. J. Davis's *The Great Harmonia* (1860).

**7. Search functions**

```r
find_books("authoritarianism", from = 1850, to = 1899, serials = "exclude")  # one row per volume, with dates and flags
word_history(c("despotism", "autocracy"), min_date_confidence = "medium")    # volumes and records, with totals
first_uses("authoritarianism", n = 20)                                       # earliest hits, doubtful dates marked
find_pages(c("authority", "liberty"), decade = 1860)                         # finds the books, then opens those files
```

## Using it properly

- **Don't let it leak into the models.** The index covers every book, including test books. Use it to build worksets, but never to
  choose a model's vocabulary, word weights or settings.
- **Respect held-out books.** The influence study keeps 80% of works aside for confirmation. Don't look up its names in those books
  before that run.
- **Say "earliest recorded use in this collection",** not "first use", and check the page image before citing it.
- **Trends describe this collection,** not English at large. Always show the number of books behind a share.
- **Large tables stay out of git.** `volumes` and `postings` stay on scratch, in `exports/` or on private storage. Volume IDs and book lists may be
  published (rule changed on 23 December), but page-level data may not.

## Volumes left out of the download

HTRC's mirror may disappear, so these couldn't wait for the index. The date filter left out about 2 million
English volumes that have a usable catalogue year, mostly because the imprint has no year.

| | Volumes | Download |
|---|---:|---|
| Books and other non-serials | 127,843, of which 119,888 are in the 2020 release | finished 23 December, 18 GB, none failed ([details](../authority/README.md#books-and-serials-the-date-filter-left-out)) |
| Serials | 1,896,344, of which 1,785,466 are in the 2020 release | finished 23 December, 662 GB, none failed |

In the hand-checked sample, 10 of the 18 volumes left out had the right decade. More than half of the dated English serial volumes had
been missing. Keep both groups marked as a supplement, outside the frozen order, so finished studies and random samples don't change. The
index should include them, with a `supplement` column. That adds 1.9 million volumes to the estimates above, and serial volumes are about three
times as large, so it could add half as much again or more.

## Storage

The backup plan for the volume files is in [HTRC_TRANSFER.md](../HTRC_TRANSFER.md) and **comes first**: the index can be rebuilt from
them, but they may not be available to download again. The files stay on scratch as the working copy.

`volumes`, `totals` and `words` may fit on a PC. Whether `postings` does depends on the trial. The research share has too little room for both
the volumes and the index until it is enlarged.

## Decisions to make

| Decision | Suggestion |
|---|---|
| Include serials by default? | Show results both ways |
| Change dates automatically? | Done by the rules above. The 54-volume check gave the right decade in 39 of 46. Searches now correct 105 wrong labels and reprints (see [corpus/README.md](../corpus/README.md)) |
| Drop any words? | No |
| Page index | Leave out |
| When to build | After the scan and the first backup, and not while the influence study is using many CPUs |
| Where the code goes | A new `corpus/` folder, with output in a new dated folder on scratch |

## French and German

**Trials finished on 25 December 2026:** [results](CORPUS_LANGUAGE_TRIALS.md). They replace the guesses below.

Added 24 December 2026. The files are [being downloaded](../authority/README.md#french-and-german). Make a separate index for each language, and leave the English one alone.

**First look.** Up to 60 volumes per language and half-century (646 in all) from the first 6,000 downloaded. They come from a few libraries, so they are not a random sample.
Before 1750 there were only 22 French and 3 German volumes.

| | Found | So |
|---|---|---|
| Grammar tags | Both languages have them: `NC`, `ADJ`, `V` in French; `NN`, `NE`, `ADJA`, `VVFIN` in German | Noun, adjective and verb counts are possible, with a list of tags for each language |
| Elision | French *l'*, *d'* and *qu'* are nearly always split off | *l'autorité* can be found as *autorité* |
| Long *s*, kept as `ſ` | The usual form in German before 1850. *Geſellſchaft* was all 393 uses found in 1750-99 | Turn `ſ` into `s` when building. It is always an *s* |
| Long *s*, read as *f* | The usual form in French before 1800 (*eft* for *est*), and common in German from 1850 to 1949: *Herrfchaft* is 42% of uses in 1900-49 | Keep it as it is, and search for the variants. *f* can be right: *fein* and *font* are real words |

Only these variants were counted. Words scrambled in other ways are missed, and still need measuring.

**Searches need variants.** The English search does this now, with [`long_s`](../corpus/README.md#searching-it). French and German can use the same code with their own cut-off
years, roughly 1800 and 1950, and their own test for real words. With `ſ` already turned into `s`, only the *f* spellings are left to try.

**Changes to the code**

- `count.py` and `search.py`: the page language, now fixed to `en`; the tags; `ſ`. `lower_noun_pages` means nothing in German, where every noun has a capital.
- `volumes.py`: the catalogue language, and these volumes have no frozen order.
- `dates.py`: test the label rules on *Bd.*, *Jahrg.*, *t.* and *année*.
- `build.sh`: run two readers in each job. The cluster reserves two CPUs for a one-CPU job, which wasted most of the English build's reservation.

### After Astra's review

[Astra's review](CORPUS_INDEX_REVIEW.md) of 24 December found no reason to rebuild the English index. I reproduced its search and date findings.

| Finding | Answer |
|---|---|
| An empty `within` searched everything, and `limit = 0` removed the limit | Fixed. Both now find nothing. `word_history()` also failed on an empty answer, and that is fixed too |
| Random draws favoured long sets | Fixed. `order = "random"` draws volumes, and `"records"` draws whole records. A random 2,000 volumes with *democracy* now span 1,996 records, not 1,391. **Draws made before this fix can't be repeated with the new code** |
| Long-*s* spellings could take in another word | Fixed. *Sorest* before 1820 had counted about 70,000 uses of *forest*. The other 28 words tested, *despotism* among them, had none |
| Added page counts can be too high | Not changed. The guide says so. No page was counted twice in two checks of 300 volumes each |
| Loose date rules | Real but rare: 453 volumes have a label year after the imprint's span, and 34 have an imprint later than the label year used. Correct the rules for the new builds. Astra has now [checked the 54 dates](CORPUS_TITLE_PAGE_CHECK.md). Also keep the catalogue year when the text never mentions a year near a much later label, call label dates medium confidence at most, and store the first issue's year and the printing year separately when a label says "reprint" |
| Coverage of the language filter | Steady in English: 81 to 92% of pages in every decade from the 1700s to the 2000s, and at most 1.4% of books with no English page (main set, books only) |

**For French and German,** follow the review's seven checks in a pilot for each language before the full build. Three decisions so far:

- **A default search must work.** `part = "main"` means the frozen English order, which these volumes don't have, so a default search would find nothing. Use all released volumes, and compare
  them with the English main set and supplement together.
- **Merge `ſ` into `s` on each page, before counting pages.** Add one column with the number of uses that had `ſ`, instead of a separate table of original forms.
- **Treat 1800 and 1950 as guesses** until they are measured on a fresh random sample.
