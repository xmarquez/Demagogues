# French and German trial indexes

## The full builds

Both finished on 25 December 2026 and passed their checks. They are in `full/` in the two folders below, made by the frozen scripts in `code-full/`.

| | French | German |
|---|---:|---:|
| Volumes, none missing or damaged | 1,115,385 | 1,359,969 |
| Rows (word and volume) | 15,799,702,331 | 25,295,201,455 |
| Words of text | 197,980,607,536 | 218,409,809,496 |
| Finished size | 55 GB | 88 GB |
| Later dates withdrawn | 401 | 447 |
| Volumes recounted from the original files, with no differences | 200 | 200 |
| Four political words, compared with the trial in every trial volume | the same | the same |

## The trials

Run on 25 December 2026, before any full build, following the seven checks in [Astra's review](CORPUS_INDEX_REVIEW.md). The rules below were chosen after seeing
these samples, so the trials are **exploratory**: they set the rules, and don't test them independently.

**The samples.** Up to 150 books and 150 serials or repeating sets for each decade of catalogue year: 9,600 French and 9,213 German volumes. Volumes were drawn at random, not
catalogue records. Shares of the whole collection use weights. Everything is on Rāpoi, in `corpus-20261225-fr` and `corpus-20261225-de`. The English index was not touched.

## What the trials found

| Question | French | German |
|---|---|---|
| Released volumes to index | 1,115,385 | 1,359,969 |
| Missing or damaged files in the sample | 0 | 0 |
| Text pages labelled as the language: books, serials | 91.5%, 88.6% | 90.7%, 89.2% |
| Pages in the language but labelled otherwise | under 0.2% to 1949, about 1% from 2000 | almost none |
| Misread long *s* ends by | 1820 (the guess was 1800) | 1950 (as guessed) |
| Changed dates withdrawn because the text disagrees | 401 of 1,790 later moves | 447 of 2,315 |

**The counts are right.** A separate, simpler program recounted every word in all 18,813 trial volumes and found no differences: 146,926,201 French and 202,568,199 German rows.
About 0.1% of rows weren't compared, because their words have broken characters. The code changed slightly after that, for the dates, so I also built a small index of 512 volumes for each
language with the final code, from reading to finishing. Its recount found no differences either.

**Page labels are good enough to use.** German serials of 1700-1729 are the exception: only 48 to 61% of their text pages are German, because many are in Latin. Between 1 and 1.6% of
volumes have no page in their catalogue language. Most really are in another language.

## Spelling

**French.** The scans read *s* as *f* in 2 to 17% of uses before 1800, about 1% in the 1800s, under 1% in the 1810s and none from 1820.

**German.** The same error affects 1 to 3% of uses in 1750-1849, 5 to 13% in 1850-1919, 2 to 8% in the 1920s, and almost none from 1950.

**German has the opposite error too.** Blackletter *f* and long *s* look alike, so *Herrschaft* becomes *herrschast* and *Verfassung* becomes *versassung*. In some decades that is a quarter or more of
all uses of *Verfassung*. The German search tries both.

**Real words are left out,** with the test the English search uses. Very common words needed a looser version: *sich* has enough misreadings in modern books for *fich* to look like a word. So a
spelling under 0.3% as common as the right one doesn't count as a word.

| Limits | Example |
|---|---|
| Some real misreadings were refused in the trial | *verfaffung*, *gesellschast*, *krast*, *schrist*. The full index has more modern books to judge by, and accepts the first two. The others weren't rechecked |
| A few accepted spellings are other words | *slug* for *Flug* |
| Pairs of real words can't be separated | *sein* and *fein*, *auf* and *aus*, *sont* and *font* |

**Still separate words:** *theil* and *Teil*, *Auctorität* and *Autorität*, and French capitals printed without accents. *Etat* is 14 to 39% of all uses of *état*, so search for both.

## Dates

The rules in [dates.py](../corpus/dates.py) move some volumes away from the catalogue's year. I compared the two years with the years printed on the first 14 pages, for up to 250 volumes of each kind:

| Change | French: new year fits better, old year fits better | German |
|---|---:|---:|
| Label gives an earlier year | 203, 4 | 229, 3 |
| Label gives a year 3 to 15 later | 93, 29 | 144, 32 |
| Label gives a year over 15 later | 116, 22 | 160, 19 |
| Imprint gives a later year | 63, 86 | 81, 84 |

**A later imprint year is no better than a coin toss.** Many are typing slips, such as 1977 for 1877. Others are true later printings.

**So the text now decides.** `index.py settle` gives back the catalogue's year, with low confidence and a warning, when a volume was moved more than two years later and either:

- its first pages have the catalogue's year but not the new one, unless many pages mention years in between; or
- the move is over 15 years and nothing in the text comes near the new year.

I applied this to every volume whose date had changed by more than two years (4,985 French and 6,700 German). Among volumes moved over 15 years, about 80% of the French ones and 89% of the German ones that keep
their new year mention years in between on over 5% of dated pages, against 10% of those that lose it. That is partly circular, because the rule uses those pages. **Nobody has compared these dates with title pages.**
Another 307 volumes keep a later year with nothing in the text to support it.

## Cost of the full builds

| | French | German |
|---|---:|---:|
| Rows | 16 billion | 25 billion |
| Finished index | 55 to 90 GB | 85 to 145 GB |
| Extra space while building | about 95 GB | about 155 GB |
| Reading, CPU hours | about 120 | about 150 |

With two readers in each job, reading used about 90% of the CPU time reserved, against 29% for English. Each reader peaked at 1.4 GB. With 64 readers, each language should take 2 to 5 hours to read
on the busy `parallel` partition, and an hour or two to sort and check.

## Two things this shows about the English index

- **Joined letters.** Some scans keep *fi* and *fl* as one character (*ﬁ*, *ﬂ*), and the English index counts *reﬂection* as a different word from *reflection*. In books of 1850-1899 that is about 10% of
  *reflection*, *definition*, *conflict* and *first*, and 5% of *office*. Other periods lose from almost none to 9%. Words without these letters, such as *democracy*, *liberty*, *freedom* and *authority*, aren't affected.
  The search can add these spellings without a rebuild. The French and German indexes already join them.
- **Later imprint years.** 8,311 supplement volumes were moved more than two years by the imprint rule that did no better than a coin toss here. No main volume was. They only affect searches with `part = "all"`.
