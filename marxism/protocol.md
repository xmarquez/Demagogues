# Protocol: democracy in Marxist books

**Draft of 23 December 2026. Not frozen.** The author has made the [decisions](#decisions), and the
[matching works](#the-matching-check). No models have been fitted and no word
lists from these books have been looked at. Once it is frozen, list every later change in the last section.

This covers Marxist books in HathiTrust. The Marxists Internet Archive would be a [second part](#second-part-the-marxists-internet-archive)
with its own protocol.

## Questions

1. **Different company?** Does *democracy* keep different company in books by Marxists than in similar books by other authors?
2. **Can one reader read the other?** How much worse does a reader trained on other books recognise *democracy* in Marxist books, and
   the reverse?
3. **Which words?** Which clues belong to one group and not the other? (Descriptive)
4. **By or about?** Do books *about* Marxism look more like Marxist books or like general ones? (Descriptive)

Questions 1 and 2 are the main tests. Everything else is exploratory.

## What we already know

These results prompted or shaped the study, so they can't count as new findings.

- **Pages that mention Marx.** In the 1970s, the leading clues to *democracy* on such pages were *dictatorship, socialism* and *equality*
  ([v4](../DEMOCRACY_V4.md)). Training only on such pages made little difference overall. That study selected pages, not authors.
- **Book counts.** The numbers below come from the catalogue and the scan of all volumes, without looking at
  other words, apart from the spellings of [Social-Democracy](#social-democracy).
- **The paper draft** says Marxist texts were predicted best. The stored results can't confirm that
  ([corrections](../notes/PAPER_CORRECTIONS.md)).

## Books

### Groups

| Group | Rule |
|---|---|
| **By Marxists** | Written by one of the 175 authors in [authors.tsv](authors.tsv), matched on the exact catalogue heading |
| **About Marxism** | "Marx" at the start of a word in the title, by anyone else. Includes critics, and Marxists missing from the list |
| **General** | Neither of these, by an author who isn't in [exclude.tsv](exclude.tsv) and has no book about Marxism. Matched to the group it is compared with |

- **Who counts as a Marxist?** Someone who led a Marxist or Communist party, or is mainly known for Marxist writing. The author
  approved a first list of 59 on 23 December 2026 and then agreed to add 116 more (`list` in the file). Claude proposed those
  names, partly from seeing who had turned up on the general side. 160 of the 175 have a book with a *democracy* page.
- **Who is left out of both groups?** The 82 names in [exclude.tsv](exclude.tsv), so that they don't blur the comparison:
  - 30 doubtful cases, whose Marxism is uncertain (such as Laski, Du Bois, Sartre and Lamont) or who changed their views (such as
    Djilas and M. N. Roy).
  - 52 others found after the list was agreed, all Marxists or close to it, such as Kamenev, Emile Burns and John Reed.
- **Who stays in the general group?** Other socialists, such as Norman Thomas, and critics of Communism.
- **Title matches** use only the title, not the statement of authorship after the "/". This removes authors who happen to be called Marx.
- **Leave out** serials, and books with no page containing the noun *democracy*. The earlier studies also used only books found by a
  search for the word.

### Periods

Decades are too thin, so use four periods. Works with at least one *democracy* page:

| Period | By Marxists | Authors | After the cap | About Marxism | Use |
|---|---:|---:|---:|---:|---|
| 1890–1916 | 93 | 18 | 85 | 12 | Descriptive only |
| 1917–1945 | 394 | 74 | 296 | 79 | Main tests |
| 1946–1968 | 746 | 116 | 517 | 198 | Main tests |
| 1969–1991 | 896 | 126 | 605 | 751 | Main tests |

Works are grouped by author and main title. These counts come from [pool.py](pool.py) and [match.py](match.py), before the
hand checks below.

**A book's period is when it was printed, not written.** A 1970s edition of Lenin belongs to 1969–1991. So this study describes what was in
circulation. A work can appear in more than one period, but only once in each.

### Limits on any one author

In each main period, five authors supply 47–68% of the *democracy* pages. So, in each period:

- **At most ten works per author,** chosen at random, with one volume of each. The table's "after the cap" column shows the effect.
- **At most 50 *democracy* pages per work** in training.
- **At most 15% of a group's *democracy* training pages** from one author. Drop pages at random until this holds.

### Matching

Match **author to author**, not just book to book. Otherwise the Marxist group would have a few authors with many works, and the general group
many authors with one each, which alone would make their word lists differ.

For each Marxist author with *k* works after the cap, [match.py](match.py) finds the unused general author whose *k* best works are
closest, and pairs the works one to one. Closeness adds up the differences in:

1. decade of printing;
2. country of publication (United States, United Kingdom, other);
3. number of usable pages;
4. number of *democracy* pages;
5. the author's year of birth, so that Marx isn't compared with people born a century later.

- **The placebo set.** Each Marxist author gets two general authors, assigned at random to the main set and the
  [placebo set](#checks), so neither has first pick.
- **Balance.** Small differences in the same direction add up, so the program prefers authors who offset them. It makes 40 random draws of works
  for each period and keeps the best balanced of those that meet the [balance rule](#checks), judged on
  length, *democracy* pages and country. It never looks at other words.
- **Pairs.** The Marxist author and the two general ones always stay together below.
- **Books about Marxism** are matched the same way, using no more works than the group by Marxists.

**What matching can't fix:** subject and translation. Marxist books are mostly about politics, and many are translated. See
[sensitivity checks](#sensitivity-checks).

### The matching check

Run on 23 December 2026. Every author found a match, and all three main periods pass the [balance rule](#checks). Each column gives the
Marxist, general and placebo sets in that order.

| Period | Works in each set | Median usable pages | Median *democracy* pages | Printed in the UK |
|---|---:|---:|---:|---:|
| 1890–1916 | 85 | 186 / 180 / 196 | 3 / 3 / 3 | 35% / 29% / 28% |
| 1917–1945 | 296 | 93.5 / 98.5 / 102.5 | 6.5 / 6.5 / 7 | 24% / 16% / 18% |
| 1946–1968 | 517 | 114 / 123 / 124 | 6 / 6 / 6 | 17% / 14% / 13% |
| 1969–1991 | 605 | 207 / 197 / 206 | 11 / 10 / 11 | 26% / 24% / 23% |

- **How close?** In the main periods, 89–96% of pairs were printed in the same decade or the next one, and 70–78% in the same country. The
  typical gap between authors' births is 6 to 9.5 years.
- **Enough pages?** Each main set has about 3,300 to 9,800 *democracy* pages after the limit on works. No author has more than 9%.
- **What's still uneven?** In 1917–1945, 24% of the Marxist works were printed in the UK, against 16% of the general ones. The other main
  periods are within 5 points.
- **The rules changed along the way,** using only names, titles, dates, places and page counts. Early versions put Communists on the general
  side, matched some people twice, ignored birth years, counted some works twice because of punctuation, took people named Marx for books about
  Marxism, or missed the balance rule. The program now makes 40 draws, and prefers those that meet the rule. The rule itself never changed.
- **What the hand checks still have to settle.** Claude's first pass, from catalogue titles, found 33 general authors or books to look at
  and 25 works that still seem to be in twice. They will be put right in one last run, once the author has been through the sheets.

Tables: [balance](../data/marxism_20261223/balance.csv) and [closeness](../data/marxism_20261223/closeness.csv). [check.py](check.py) confirms the
rules separately, and a repeat run gave the same books.

## Pages

Use the existing page rules: English, body text, at least three sentences, and alphabetic nouns, verbs and adjectives of two letters or more.

- **Label:** the page has the noun *democracy*, in any case.
- **Hidden words:** *democracy*, and every word beginning *democra-* or *socialdemocra-*.
- **Training pages:** *democracy* pages up to the limits above, and up to three other pages from the same work for each. Cut the larger
  group to the size of the smaller, so both readers learn from the same number of pages of each kind.
- **Test pages:** all usable pages.

### "Social-Democracy"

HathiTrust's files store the hyphenated form as a separate word. In 60 volumes by leading Marxists, *social-democracy* appeared 1,420
times, *socialdemocracy* 172 times and *democracy* 6,838 times. So:

- the hyphenated and closed forms **don't** count as *democracy*, here or in the earlier studies;
- the two-word form *Social Democracy* **does**, and can't be told apart from other uses. On 1,016 of the 3,390 *democracy* pages, the word
  *social* also appeared with no *social-democra-* form. Many of those will be ordinary uses of *social*.

Save a flag for each page with any *social-democra-* form, and one for the separate word *social*, for the sensitivity checks.

## Readers

All four, with the [v4](../v4/README.md) settings and no new tuning: elastic net (alpha .1, up to 65 penalties), linear SVM, naïve Bayes and
XGBoost. **The elastic net decides the main tests.** The others show whether a result depends on the reader.

- **Folds.** Divide the pairs into five folds. For each fold in turn, test on it, use the next for calibration and train on the other three.
  Every work is tested once, by readers that haven't seen its author or its matched author.
- **Vocabulary.** Up to 30,000 word and tag pairs from the training pages of both groups together, used by at least three authors. This
  stops one author's favourite terms from filling the lists.
- **Weighting.** Each reader uses its own training pages for word frequencies.

## Measures

### 1. Different company

1. Divide the pairs at random into two halves. Train a reader on each group in each half: Marxist 1 and 2, general 1 and 2.
2. Turn each reader's positive weights into shares by spelling, and compare them with Jensen–Shannon divergence in bits.
3. **Separation** = the average of (Marxist 1, general 2) and (Marxist 2, general 1), minus the average of (Marxist 1, Marxist 2) and
   (general 1, general 2). No comparison involves the same authors or a matched pair.
4. Average over three random divisions.
5. Repeat 99 times after randomly swapping the labels within pairs. This shows how much separation to expect if the labels meant
   nothing.

**Supported in a period** if the real separation is larger than at least 95 of the 99 shuffled ones. Call it a general finding only if it
holds in all three main periods.

### 2. Reading across groups

On the same test pages, compare average precision for a reader trained on the same group with one trained on the other:

| | Loss |
|---|---|
| Marxist test pages | Marxist reader minus general reader |
| General test pages | General reader minus Marxist reader |

Report both, and their average. Resample pairs 1,000 times for a 95% range, keeping the fitted models. **Supported in a period** if the range for
the average is above zero. Never compare average precision between the two sets of pages, because *democracy* may be more common in one.

### 3. Which words

A clue **belongs to** a group if it is in the top 50 in at least four of five folds there and at most one in the other, and appears on
*democracy* pages by at least five authors. List people's names separately. For XGBoost, give each word's direction, because its importance
has no sign.

### 4. By or about

Repeat measure 1 between books by Marxists, books about Marxism and general books, using equal numbers of works. Report all three
distances.

## Checks

Report all of these, whether or not they succeed.

1. **Right books.** Someone checks all 175 headings, and 100 random titles from each of the two Marxist groups. At least 95 "by" and 90 "about"
   titles are correct.
2. **Good matches.** After matching, the groups differ by less than 10% in median length and median *democracy* pages. Otherwise, fix the
   matching before fitting.
3. **Known answer.** In 1917–1945, at least three readers have three or more of *bourgeois, bourgeoisie, proletariat, proletarian, workers*
   and *dictatorship* in the Marxist top 50. If not, find out why before going on.
4. **Placebo.** Two matched general sets show no separation by the rule in measure 1.
5. **No single author.** The separation stays above zero when each of the five largest authors is left out in turn, with their pair.

**Too little data.** If a period has fewer than 100 works or 20 authors on either side after matching, make it descriptive.

## Sensitivity checks

Repeat the main tests with the elastic net:

| Change | Why |
|---|---|
| Authors who wrote mainly in English only (`english` in the list) | Differences might come from translators' English |
| Without leaders and senior officials of ruling parties (`ruler`) | Official speeches may be a genre of their own |
| Count *social-democracy* as *democracy* | Earlier studies left it out by accident of spelling |
| Drop pages with any *social-democra-* form | Removes most talk of the party |
| Only works first printed in the same period, where the catalogue allows | Separates new writing from reprints |
| Hide *democracy* alone | Comparable with the main website |

**The English-only check can stand on its own.** With the first 59 authors it had only 83 to 97 works in each main period. With 175 it has
133, 252 and 236, by 34 to 54 authors, which is above the minimum. If it disagrees with the main result, say that translation could
explain the difference.

## What the results could mean

| Result | Reading |
|---|---|
| Separation and transfer loss | Marxist books surround *democracy* with different words, enough to matter for recognising it |
| Separation, no loss | Different emphasis, but a shared core that is enough to recognise the word |
| Neither | No difference this method can detect with these books. It wouldn't show that Marxists meant the same thing |
| "About" books are close to "by" books | The vocabulary may belong to the subject more than to the authors' politics |

## Limits

- **The word isn't the meaning.** A Marxist attacking "bourgeois democracy" and one defending "socialist democracy" both count.
- **Subject and politics are mixed.** A Marxist work on strategy differs from a matched general book in topic as well as outlook.
- **The list isn't complete.** It favours authors Claude and the author recognised, and those kept by mainly American libraries.
- **Translations** reflect the translator's words and time.
- **Many of these books were used in earlier studies.** The groups and tests are new, but the books aren't a fresh sample.
- **Page counts have no word order.** *Dictatorship* may be a contrast with *democracy*, or part of "dictatorship of the proletariat".

## Running it

The [index](../notes/CORPUS_INDEX_PLAN.md) isn't needed. The scan and the volume files are already on scratch. Books that mention Marx only
in the text could be a fourth group once the index is built.

| Step | Where | Notes |
|---|---|---|
| 1. Choose books and match | Local, from the catalogue and scan | Done, see [the matching check](#the-matching-check). Hand checks under way, using [sample.py](sample.py) and [sheets.py](sheets.py) |
| 2. Read pages | Rāpoi | About 6,300 volumes. Perhaps 2 CPU-hours, judging by the scan's speed |
| 3. Main fits | Rāpoi | 2 groups × 5 folds × 4 readers × 3 periods = 120 fits, and as many again for "about" |
| 4. Shuffled fits | Rāpoi | About 1,200 small elastic nets per period |
| 5. Checks and tables | Local | |

Time one fit before setting resources, and finish the main fits before the shuffled ones. Use a new dated scratch folder, and don't
start while the index build needs the CPUs.

Code goes in `marxism/`, private results in `exports/marxism-<date>/` and aggregate tables in `data/marxism_<date>/`.

**Names.** The [influence study](../influence/protocol.md) keeps 80% of works aside and says not to look up its names in them. These word
lists will show names such as Lenin and Kautsky. Either finish that study's confirmation first, or keep names hidden here until then.

## Second part: the Marxists Internet Archive

This would show what Marxists **wrote** in a period, not what was in print. The archive has about 25,000 dated texts, and 6,345 of them use
*democracy*. It needs its own protocol, because:

- **Texts aren't pages.** Half have under 1,200 words. They would need splitting into page-sized pieces and tagging, from the full HTML on the
  external drive.
- **Hyphens were split** in the saved word counts, so *Social-Democracy* counts as *democracy* there. In the Lenin texts on this
  computer it makes up 39% of uses. Make both collections treat it the same way.
- **Authors are even more concentrated.** Lenin wrote 62% of the *democracy* texts in the 1900s.

The simplest first use is as another test set: can the readers trained here recognise *democracy* there?

## Decisions

Made by the author on 23 December 2026.

1. **Authors.** Keep the first 59, including Bernstein, Strachey, Marcuse and the rulers. Later the same day: add 116 more, and keep
   the 30 doubtful cases out of both groups.
2. **Periods.** As in the table: main tests for 1917–1945, 1946–1968 and 1969–1991, with 1890–1916 descriptive only.
3. **Dates.** Use printing dates, so the study describes what was in circulation. Dates of writing belong to the second part.
4. **Hand checks.** Shared between the author and Claude. Report who checked what.
5. **Influence study.** Wait for its confirmation run if that is close. Otherwise hide people's names in the word lists.

## Changes made after freezing

None yet.
