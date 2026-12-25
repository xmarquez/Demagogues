# Corpus index

**French and German:** [full indexes](../notes/CORPUS_LANGUAGE_TRIALS.md) were built on 25 December 2026, in `corpus-20261225-fr` and `corpus-20261225-de`.
Use `language = "fr"` or `"de"` in any search.
The same scripts serve all three languages. A file called `LANGUAGE` in the run folder, holding `fr` or `de`, chooses one.

A searchable index of the whole corpus, following [the plan](../notes/CORPUS_INDEX_PLAN.md). [The full build](#the-full-build) finished on
24 December 2026 and passed its checks. [Search it from R](#searching-it).

It runs on Rāpoi in `/nfs/scratch/$USER/corpus-20261223`. `volumes.parquet` is too large for git, so it stays there or in `exports/`.

## Searching it

From the project folder, on the VUW network or VPN:

```r
source("corpus/search.R")

find_books("despotism", from = 1790, to = 1799)                        # one row per volume
word_history(c("despotism", "autocracy")) |> plot_history()            # over time
first_uses("authoritarianism", n = 20)                                 # earliest, with doubtful dates marked
find_pages(c("authority", "liberty"), from = 1860, to = 1869)          # both words on one page, with links
word_history(c("freiheit", "freyheit"), language = "de")                  # German. French is "fr"
```

Each search runs as a short cluster job and takes about 10 to 30 seconds. `find_pages()` opens the original files, so it takes a random 2,000 volumes
unless you change `limit`.

**What a search covers unless you say otherwise:** volumes marked as books, in the main set, with any date confidence.

| Setting | Choices |
|---|---|
| `serials` | `"exclude"`, `"include"`, `"only"`. Repeating sets count as serials here, because they are often misdated |
| `part` | `"main"`, or `"all"` to add the 1.9 million volumes the finished studies' date filter left out |
| `min_date_confidence` | `"low"` (everything), `"medium"`, `"high"` |
| `within` | A vector of volume IDs, or a saved list. `"democracy-2026-07"` is the workset the *democracy* studies drew on (1,560,224 volumes). An empty vector finds nothing |
| `language` | `"en"`, `"fr"` or `"de"`. See [French and German](#french-and-german) |
| `order` | For `find_books()` and `find_pages()`. `"random"` draws volumes. `"records"` draws whole catalogue records, and `limit` then counts records |
| `long_s` | `TRUE` also counts misread spellings from before 1820 (1950 in German). See below |

**Old spellings of *s*.** Before about 1820 many books print a long *s* (ſ) inside words, and the scans often have *deſpotiſm* or *defpotifm* for *despotism*. In the
1700s to 1790s these make up 55 to 70% of all uses of *justice*. **For any word with an *s* that isn't its last letter, use `long_s = TRUE` if your search goes back before 1820:**

```r
word_history("despotism", from = 1700, to = 1849, long_s = TRUE)
```

- It tries *s*, *ſ* and *f* in every such place, adds up the uses in each volume, and says which spellings it added. Volumes from 1820 on are counted as before.
- **Spellings with *f* that are real words are left out,** such as *wife* for *wise*. A spelling counts as real if modern books (1900–2009) use it more than 0.4 times per
  million words, or more than 0.05 times and over 1% as often as the right one. This was tuned on 54 pairs. It is cautious: it also leaves out *fo* for *so*. A misread real word is left out
  too: *foreſt* is a *forest*, not a *sorest*. The same goes for any other word in the same search.
- **The reverse isn't fixed.** Before 1820, counts of *wife*, *found* or *fame* include misread *wise*, *sound* and *same*.
- Use volumes, occurrences and pages. **Don't use the noun, adjective and verb columns** with this setting, because misread words are often tagged wrongly.
- Other scanning errors are still missed.

### French and German

```r
word_history("verfassung", language = "de", long_s = TRUE)
find_books(c("liberté", "égalité"), from = 1789, to = 1799, language = "fr")
```

- **Use `long_s = TRUE` for German words with an *s* or *f*, up to 1949.** It adds 22% to *Verfassung* in 1850-1899 and 11% in 1900-1949, but under 1% to *Freiheit* and *Staat*. For French it matters before 1800.
- **Add older spellings yourself.** *Freyheit* has 762,701 uses, and is a different word from *Freiheit* here. The same goes for *theil* and *Teil*, and for French capitals without accents (*Etat*, *État*).
- German scans mix up *s* and *f* both ways, so the search tries *herrschast* as well as *herrfchaft*. Pairs of real words, such as *sein* and *fein*, can't be separated.
- `part` makes no difference: there is one set of volumes. Compare it with English `part = "all"`. There are no saved lists.
- `old_s` counts the uses printed with *ſ* that the scan kept. They are already in `occurrences`. German has no `lower_noun_pages`, because all its nouns have capitals.
- There are few early books. The German index has 1,153 volumes marked as books for 1700-1749, and the French one 8,898.

**Measures in `word_history()`**

| Column | Question |
|---|---|
| `share_volumes`, `share_records` | How widely was it used? |
| `share_pages` | On how many of the pages in that language? |
| `per_million` | How often? "Words" here include numbers and punctuation |
| `per_volume` | How heavily, in the volumes that use it? |

**Reading the results**

- They describe this collection, not all English books. There are few books before 1800, and few after 2009 (68 in 2019), so ignore the ends.
- Words are single and in lower case. There are no phrases, and spellings and plurals are separate words.
- `first_uses()` finds misdated books first, because errors look early. `doubtful` marks many of them but not all: in one test the text gave away 70%.
  Check the page before citing one.
- Don't use the index to choose a model's vocabulary, weights or settings, or to look up the influence study's names in the works it
  has set aside.

**Example:** [frequency.R](frequency.R) redraws the paper's *democracy* figures ([note](../notes/FREQUENCY_NOTE.md)).

[check_search.R](check_search.R) compares the searches with the scan and with the original files. [search.py](search.py) does the work on the cluster. After changing it, copy
it to a new folder in all three run folders, with `language.py`, `count.py` and `date_fixes.csv`. Set `CORPUS_SEARCH` to that folder's name to test it, then rename the folder to `search`.

## The table of volumes

[volumes.py](volumes.py) makes one row for each of 9,127,095 English volumes with a catalogue year from 1700 to 2019:

| `part` | Volumes | |
|---|---:|---|
| `main` | 6,825,063 | In the frozen random order. All finished studies draw on these |
| `supplement` | 1,905,354 | Left out by the date filter, and downloaded separately |
| `not in release` | 396,678 | No word counts in the 2020.03 release |

`vol` is a short number. Main volumes come first, in the frozen order. `random_key` is a fixed random number for each catalogue
record: sort any filtered set by it to get a random sample.

`serial_type` is `serial` (catalogue format `SE`), `repeating set` (not a serial, but its volumes carry labels from three or more
different years) or `book`.

## Dates

`best_year` is the year to use for new work. [dates.py](dates.py) gives the rules, and `rights_year` keeps the catalogue's year.

| Change, in the main part | Volumes |
|---|---:|
| Moved later: the label shows the volume can't be as old as the catalogue says | 12,962 |
| Moved earlier: a set dated by its last volume, whose label gives an earlier year within the imprint's span | 13,273 |
| Changed decade, either way | 16,399 (0.24%) |

**How good are the dates?** In the 100 eighteenth-century volumes checked against title pages for the old `hathi` project:

| `date_confidence` | Right decade | Share of the main part |
|---|---:|---:|
| high | 73 of 76 | 92% |
| medium | 8 of 11 | 5% |
| low | 7 of 13 | 3% |

The rule for low confidence was adjusted after seeing this sample, so it isn't an independent test. The sample also covers only
the 1700s.

In random samples of changed volumes, the year printed most often in the text was compared with the two candidates:

| | Near the label | Near the catalogue year | Neither |
|---|---:|---:|---:|
| Label at least 10 years later (high confidence) | 75 | 10 | 30 |
| Label at least 10 years earlier, books | 82 | 0 | 22 |

A label gives the year a volume *covers*, which is nearly always close to when it was printed, but not for later reprints.

**High confidence isn't proof.** It means the catalogue agrees with itself. Some files hold a different book altogether: the 1834 book on
teeth contains text from the 1970s or later. Years printed in the text will flag some of these once the index is built.

**Checked against title pages.** [Astra compared 54 volumes](../notes/CORPUS_TITLE_PAGE_CHECK.md) whose decade had changed, all out of copyright,
with their scans. Of the 46 with a usable date, the new year has the right decade in 39 and the catalogue in 4. Three of the misses are 20th-century reprints
that the new year dates by their first issue. For the history of a text, that is the better date.

| Catalogue year | Checked | Right decade | Counting reprints by first issue |
|---|---:|---:|---:|
| 1700-1849 | 16 | 11 | 12 |
| 1850-1926 | 30 | 28 | 30 |

So **changed dates are least reliable before 1850.** The sample was drawn from changed volumes only, and covers none catalogued after 1926.

**Searches correct 105 doubtful labels.** Some labels give the wrong century: a dictionary of 1735-41 is labelled "1835" and "1841". Others hold a donor's
name and date ("Tilden 1895"). A volume really printed that late nearly always mentions a year near the label's. Of 3,432 volumes moved more than 15 years later, with
years on at least five pages, 105 never do, and have years between the two dates on under 5% of those pages. They include both wrong labels in Astra's sample
and none of the right ones, though the 5% limit was set after seeing them. Read one by one, they look like
wrong labels or reprints, and for both the catalogue's year is better.

[date_fixes.csv](date_fixes.csv) lists them. Searches give them the catalogue's year and low confidence, with the warning "label year not supported by the text".
The index files still hold the label's year. A fix stops applying if a rebuilt index gives the volume another year. To add a volume, add a line and copy the
file to the cluster beside `search.py`. Smaller errors remain, because only moves of more than 15 years were checked.

## Trial of the word index

Run on 23 December 2026 on 10,000 random main volumes, plus two chosen for checks. It is in `trial/`. A separate trial of 500
random serials from the supplement is in `trial-serials/`.

[count.py](count.py) counts the words in one volume and [index.py](index.py) runs the steps.

**Accuracy: no differences found.**

| Check | Result |
|---|---|
| The eight scanned words against the scan: matching, noun and adjective pages | the same in all 10,002 volumes |
| English and usable pages against the scan | the same in all 10,002 |
| Every count of every word against a separate, simpler program | the same in 240 volumes, 2.65 million rows |
| Repeated pairs of word and volume | none |
| *Authoritarianism* in Davis (1860) and Spear (1857) | found |

**Size and time**

| | Main volumes | Serials left out by the date filter |
|---|---:|---:|
| Rows for each volume | 9,469 | 20,404 |
| Bytes for each row | 5.8 | 5.5 |
| Seconds to read a volume | 0.20 | 0.43 |

Projected to all 8.7 million volumes ([the full build](#the-full-build) has the real figures):

| | Estimate |
|---|---|
| Rows | about 100 billion |
| Finished index | 500–700 GB, about 60% of it for the main volumes |
| Peak space while building | 1.1–1.4 TB |
| Reading | about 600 CPU hours: 9 to 10 hours on 64 CPUs |
| Sorting | about 60 CPU hours |

Bytes per row rose from 5.6 to 6.1 between 1,000 and 10,000 volumes (measured on one stretch), so the size is the least certain figure.

**Searches took under 0.1 seconds,** for rare words, common words and pairs. In the full index a common word has about 900 times as many
rows, so expect seconds.

**Vocabulary:** 14.4 million different words in 10,000 volumes. 81% are in only one volume and 0.9 million are in five or more. Those
0.9 million account for 83% of the rows.

**Memory:** reading takes about 1 GB, but one giant volume needed 3.4 GB, so ask for 5 GB. Sorting 95 million rows took 12 GB. Use about 500
stretches for the full build, which makes each about 200 million rows, and ask for 32 GB.

**Fixed after the first run.** The word list was made for the whole index at once, and every task loaded the full list of volumes.
Neither would have worked at full size. The word list is now made one stretch at a time, and gave the same 948,647 words.

**Plural names aren't counted as nouns.** The features tag words like *Authoritarians* and *Democracies*, when capitalised, as `NNPS`. The scan
leaves that tag out, so the index does too. Those pages still count in `match_pages` and `usable_pages`.

## The full build

Finished on 24 December 2026 with [build.sh](build.sh). It covers 8,730,417 volumes: 6,825,063 main and 1,905,354 in the supplement. None was missing or
damaged. It is in `full/`, made by a frozen copy of the scripts in `code-full/`, from before
the French and German changes.

| | |
|---|---:|
| Rows (word and volume) | 93,962,592,467 |
| Words of text counted | 1,388,220,152,567 |
| Size | about 320 GB, nearly all of it `postings/` |

**A plain search includes the supplement.** *Democracy* is in 2,060,144 volumes, of which 1,577,842 are main. To match the finished studies, join to
`volumes.parquet` and keep `part = 'main'`.

**Checks: no differences found.**

| | Main | Supplement |
|---|---|---|
| Page totals, and the eight scanned words, against the scan | all 6,825,063 volumes | not possible: the scan didn't cover them |
| Every word in 12 of the 512 stretches, recounted from the original files | 154 volumes | 46 volumes |

So the supplement has been checked less thoroughly. The recount compared 43,232 rows.

| Stage | Job | What it does |
|---|---|---|
| `ix-cuts` | 3943245 | Divides the alphabet into 512 stretches, using 2,000 volumes |
| `ix-read` | 3943246 | Counts words in 512 parts, on 64 CPUs |
| `ix-read2` | 3943247 | Redoes any unfinished parts with more memory |
| `ix-sort` | 3943248 | Sorts the 512 stretches, on 64 CPUs |
| `ix-sort2` | 3943249 | Redoes any unfinished stretches with more memory |
| `ix-finish` | 3943250 | Checks the totals and writes the smaller tables |
| `ix-check` | 3943251 | [check.py](check.py): compares all main volumes with the scan, and recounts 200 volumes |

**Time.** Reading took 15 hours, not the 9 to 10 projected: 842 hours of running time and 497 of CPU time. Jobs on busy or slow machines took up to twice as long
as others. Sorting took two hours and 68 CPU hours. The cluster reserves two CPUs for each one-CPU job, so only 29% of the CPU time reserved for
reading was used. Reading peaked at 2.4 GB of the 6 GB requested, and sorting at 23 GB of 32.

The temporary `read/` folder (519 GB) was deleted after the checks passed. If a later build stops, queue it again with `build.sh`'s commands from the stage that
failed. Finished parts are kept.

## Running it

```bash
apptainer build corpus.sif corpus/corpus.def        # set APPTAINER_CACHEDIR and APPTAINER_TMPDIR to a folder in /tmp first
DUCKDB_MEMORY=16GB sbatch -J co-volumes -c 8 --mem=24G -t 40 corpus/job.sh volumes.py     # two minutes
```

```bash
sbatch -J co-list -c 2 --mem=8G -t 20 corpus/job.sh index.py sample trial main 10000
sbatch -J co-cuts -c 1 --mem=5G -t 20 corpus/job.sh index.py stretches trial 4
sbatch -J co-read --array=0-19 -c 1 --mem=5G -t 20 corpus/array.sh read trial 20
DUCKDB_MEMORY=6GB sbatch -J co-sort --array=0-3 -c 4 --mem=10G -t 20 corpus/array.sh sort trial 20
DUCKDB_MEMORY=5GB sbatch -J co-finish -c 2 --mem=8G -t 20 corpus/job.sh index.py finish trial
```

Each step needs the one before it to finish.

The folder links to `cache`, `order`, `catalogue.txt.gz` and `release.txt`, and `worksets/` has copies of `files.py` and `collect.py` for the test.
Run `py -B corpus/test.py` locally for the date rules, and in the container for everything.

DuckDB is version 2, which differs from older examples: use `connect().execute(...).fetchall()`.
