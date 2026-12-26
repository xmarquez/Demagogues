# Protocol: did usage of *democracy* become broader or narrower?

Written 26 December 2026, before measuring any page. This is step 2 of the [diversity plan](../notes/DIVERSITY_PLAN.md), redesigned to
use the [corpus index](../corpus/README.md). The plan would have used v6 and then v4 books. A fresh sample is cleaner and covers more decades.

## Question

Are pages that mention *democracy* more alike in some decades than in others, compared with other pages of the same books?

**The claim to test.** Page groups in v6's test books hinted that *democracy* broadened until about 1900 and then narrowed.

## Books

- **Source.** The index: main part, books only (no serials or repeating sets), `best_year` in the decade, medium or high date confidence.
- **Not used before.** Leave out all 79,429 catalogue records drawn for v6, where the hint was seen.
- **One volume per work.** A work is the same author (surname and first given name) and the same main title. Records without an
  author stay separate.
- **Two samples per decade, in random order.**
  - `democracy`: works with the noun *democracy* on a usable page.
  - `shared`: works with all three nouns. This is the fair comparison between *democracy*, *liberty* and *freedom*.
- **Settings books.** The first 200 works in each 1860s sample are used only to choose settings, and then discarded.
- **Decades.** 1840s–2000s. The 1820s, 1830s and 2010s are shown but are tentative: few books, and v6 used most of the 1830s.

The influence study has set aside most works for confirming which authors are named. This study doesn't look up or report any names.

## Pages

- English body text with at least three sentences and at least 120 words of three or more letters.
- **Word pages** have the noun, in any case. **Other pages** have none of the three nouns.
- Hide the families of all three words (*democra-*; *liberty, liberties, libertarian-*; *free, freed, freer, freedom-* and so on).
- Keep up to four random pages of each kind per book. Use only books that have every kind their sample needs.
- **Near copies.** If pages of two works match closely (cosine over .8), drop the work that comes later in the random order.
- Use at most 1,000 works per sample and decade.

## Measure

1. **One vocabulary and one set of weights for all decades.** Words of three or more letters found in at least 25 sampled books, without the 150
   found on most pages. Weight is log(1 / share of other pages with the word), each decade counting equally.
2. Take one random page per book and draw 50 vocabulary words from it, so that page length has no effect. Repeat 20 times.
3. Average cosine similarity over all pairs of pages from different works.
4. **Concentration** = 1 − (average distance between word pages ÷ average distance between other pages of the same books).
   Zero means they are as varied as the rest of their books. Higher means more alike.
5. Intervals: resample works 500 times, using the same works for word pages and other pages.

Also report the ratio of the two similarities, which is easier to read, and similarity **within** books (two pages at least ten apart).

## What counts as support

| Claim | Support needed |
|---|---|
| Narrowed after 1900 | Concentration rises from the 1900s to the 2000s in the `democracy` sample, **and** by more than for *liberty* in the `shared` sample. Both 95% intervals exclude zero |
| Broadened before 1900 | Concentration falls from the 1840s to the 1900s, with an interval that excludes zero |

Also report the same contrasts with three-decade averages (1840s–60s, 1890s–1910s, 1980s–2000s), and *democracy* against *freedom*.
If single decades and averages disagree, say so and don't claim support.

## Checks

Repeat without changing anything else:

1. **Lower case only.** Count only pages with *democracy* in lower case. This removes most book titles and "the Democracy" as a party name.
2. **No lists.** Drop pages in the top 10% for numbers or for capitalised words, such as indexes, bibliographies and advertisements.
3. **First editions.** Only works whose earliest volume in the index is from that decade.
4. **US books only, and UK books only.**
5. **Another measure.** Jensen–Shannon divergence between bundles of 20 pages, on the same scale of concentration.
6. **Another weighting.** Weights worked out separately for each decade.
7. **Longer draws.** 80 words per page rather than 50.

## Are 1,000 works per decade enough?

Added 26 December 2026, before measuring the main sample. The 1860s settings books suggest an interval of about ±.03 around each decade's ratio with
1,000 works ([precision.R](precision.R)), so about ±.04 for a change between two decades. The ratio there is about 1.2.

**A change of .05 is the smallest worth reporting.** That is a quarter of how far the 1860s ratio is above 1.

| Interval for the change after 1900 | Conclusion |
|---|---|
| Excludes zero | A change, if the other rules are met |
| Includes zero and lies within ±.05 | No change worth reporting |
| Includes zero and goes beyond ±.05 | **Undecided, not "no change".** Read the next 1,000 works in the same random order, once, and report both results |

Also check that:

1. **Two halves agree.** Split the works into odd and even places in the random order and measure each separately.
2. **The answer settles.** Measure the first 250 and 500 works as well as all 1,000. The ratio shouldn't drift, and the interval should shrink.

More books can't fix a biased sample, such as changes in the kinds of books collected. The other checks address that.

## Limits known in advance

- Similar words show similar *subjects*. They don't show agreement about what democracy means.
- The measure can say whether usage narrowed, not what it narrowed to.
- The kinds of books collected change over time. Comparing with other pages of the same books removes only part of that.

## Changes

**Before reading any main-sample page,** after looking at the 1860s settings books:

1. **The ratio of similarities is now the headline** ("*democracy* pages are 1.2 times as alike as other pages of the same books"). Similarity grows
   almost in step with the number of words drawn (.005 at 25 words, .009 at 50, .014 at 80), so the size of concentration is arbitrary. The ratio isn't
   affected. **A claim now needs both measures to agree,** each meeting the rules in the table.
2. The checks use 10 draws, because 5 and 20 gave the same answer. The main results keep 20.
3. At most 1,150 works are read per sample and decade, not 1,500. Of 200 settings books, 198 passed the page rules and 6 were near copies.
