# Democracy, liberty and freedom in the same books

22 December 2026 · HathiTrust Extracted Features · [Design and reproduction](v6/README.md) · [Corrected tables](data/corrected_20261222/v6/)

**In all six decades, *liberty* and *freedom* are predicted by more similar words than either shares with *democracy*. They have
drifted apart since the 1860s, mostly after the 1940s. From the 1940s on, *democracy* is consistently closer to *freedom* than to
*liberty*. Before that there is no clear pattern.**

## Why this study

In [v5](DEMOCRACY_V5.md) each word has its own set of books, so a difference between two words could be a difference between
two sets of books. Here all three words are predicted on the same pages of the same books.

The study covers six decades: the 1830s, 1860s, 1900s, 1940s, 1970s and 2000s. Each has five training draws of 1,500 books,
with 120 books for calibration and 200 for testing. There are three samples of books:

| Sample | Books included |
|---|---|
| All three | Matched the searches for all three words |
| Democracy | Matched the search for *democracy* |
| Any | Matched at least one of the searches |

There is one reader, the elastic net. The results below use the "all three" sample unless they say otherwise.

## The search was too short, and has been rerun

The original models tried 35 penalties, and in 523 of 810 fits the best was the last one tried. All of them were refitted with 75.
The first 35 penalties gave back every published score, word list, similarity and transfer result before anything was
corrected.

The counts below combine the three overlapping samples. For each decade there are 15 comparisons (five training
draws per sample). Closeness here means smaller Jensen–Shannon divergence between positive word weights with
all three nouns hidden. The draws share test books, so they are not independent replications.

| Finding | After the longer search |
|---|---|
| *Liberty* and *freedom* are the closest pair | **Holds** in 88 of 90 draws |
| They have grown apart since the 1860s | **Holds**, but the change is about half as large |
| *Democracy* is closer to *freedom* than to *liberty* from the 1940s | **Holds** in all 45 draws |
| *Liberty* is a leading clue to *democracy* before 1940 | **Does not hold** in these books |

With only the target hidden, mean test average precision changed as follows. Each draw has equal weight.

| Books and decades | *Democracy* | *Freedom* | *Liberty* |
|---|---:|---:|---:|
| All three searches matched, six decades (30 draws per noun) | .255 → .271 | .256 → .263 | .281 → .284 |
| All samples combined, six decades (90 draws per noun) | .240 → .249 | .220 → .224 | .241 → .244 |

Within the sample matching all three searches, *democracy* gained most in the 1830s, from .220 to .260.

**One part remains unreliable.** In the "any" sample, *democracy* appears on only 91 test pages in the 1830s and 109 in the
1860s. Nine of those fits still chose the last penalty, and the weaker penalties often scored worse on the test books. That
points to too little data, not too short a search. Use the other two samples for *democracy* in those decades.

## How similar are the words that predict each noun?

All three nouns are hidden. The scale runs from 0 (identical weights) to 1 (nothing in common).

| Jensen–Shannon divergence | 1830s | 1860s | 1900s | 1940s | 1970s | 2000s |
|---|---:|---:|---:|---:|---:|---:|
| *liberty* and *freedom* | .65 | .61 | .62 | .63 | .71 | .69 |
| *liberty* and *freedom*, original search | .59 | .53 | .59 | .60 | .70 | .68 |
| *democracy* and *freedom* | .81 | .82 | .83 | .70 | .77 | .76 |
| *democracy* and *liberty* | .81 | .84 | .83 | .79 | .82 | .85 |

- **The drift between *liberty* and *freedom* is clear but modest.** The five draws for the 1860s (.59–.64) don't overlap with those
  for the 2000s (.67–.71). The same is true in the other two samples. The change falls mainly between the 1940s and 1970s.
- ***Democracy* and *freedom* were closest in the 1940s.** That is also when *arsenal*, *education*, *american* and
  *fascism* were leading clues to *democracy*.
- **Before the 1940s, *democracy* was not consistently closer to either word.** Across the three samples, it was closer to
  *freedom* in 21 of 45 draws before the 1940s and 45 of 45 in the three later decades. Cosine similarity gives 10 of 45
  and 44 of 45 respectively.

## Can a model tell the words apart?

These models see pages that contain one of two nouns but not the other, with all three hidden, and say which noun was there.
A score of .5 is guessing. The within-book score compares pages from the same book, so it can't be earned by recognising the
kind of book.

| Within-book ROC AUC | 1830s | 1860s | 1900s | 1940s | 1970s | 2000s |
|---|---:|---:|---:|---:|---:|---:|
| *democracy* or *freedom* | .88 | .82 | .78 | .75 | .77 | .77 |
| *democracy* or *liberty* | .87 | .81 | .79 | .77 | .75 | .80 |
| *liberty* or *freedom* | .71 | .66 | .65 | .66 | .63 | .68 |

*Liberty* and *freedom* are hard to tell apart inside one book, but not impossible. Scores across all pages are higher, so part of the
difference lies between kinds of books.

**Recurring words that separate them** (in at least four of five draws):

| | Leaning to *liberty* | Leaning to *freedom* |
|---|---|---|
| 1860s | *take, civil, personal, set* | *slavery, free* |
| 1900s | *fraternity, lecky, equality, property, civil, statue* | *trade, free, slavery* |
| 1940s | *fraternity, bonds, loan, statue, pursuit, equality* | *press, academic, speech, seas, free, india* |
| 1970s | *fraternity, equality, mill, statue, property* | *academic, press, choice, information, speech, black, fighters* |
| 2000s | *statue, fraternity, mill, equality, deprived* | *expression, movement, fighters, press, speech, struggle, black* |

Many of these come from set phrases: take the liberty, Statue of Liberty, Liberty Loan, freedom of the seas, freedom fighters. The
data have no word order, so the phrases are inferred.

## Where these results qualify the earlier ones

The [guide](notes/GUIDE.md) reports that *liberty* is a common clue to *democracy* until the 1940s. Here, with the same model on shared books,
it is not. The table counts top-50 lists out of 15 (three samples × five draws), with only the target hidden.

| Clue → target | 1830s | 1860s | 1900s | 1940s | 1970s | 2000s |
|---|---:|---:|---:|---:|---:|---:|
| *liberty* → *democracy*, longer search | 0 | 1 | 0 | 6 | 1 | 0 |
| *liberty* → *democracy*, original search | 2 | 8 | 5 | 11 | 5 | 0 |
| *freedom* → *democracy*, longer search | 0 | 2 | 0 | 15 | 9 | 13 |

- With weaker penalties, more specific words such as *aristocracy*, *oligarchy* and *theocracy* push *liberty* off the list. It may still have
  some weight.
- These models had 1,500 training books, against 3,000 in v4 and v5, and used different books.
- So the claim that *liberty* fades rests on the other three readers. For the elastic net, *liberty* was only prominent in the
  1940s here. What holds in both studies is the arrival of *freedom* by the 1940s.

## Limits

- The label is the word on the page, not its meaning or the author's view of it.
- The "all three" sample favours long, general books. The samples share many books, so they aren't independent checks.
- Divergence depends partly on how many words the models use. Compare decades and pairs, not single values.
- The test books had already been examined with the original search. This is a correction, not a fresh confirmation.
- Weaker penalties bring in rare words from a few books (*clytemnestra*, *pamplona*). Look for words that recur across draws.
- The six page groups in the original v6 tables don't use the penalty and are unchanged. They describe topic and genre, not
  usages of *democracy*. See the [original grouping method](v6/README.md#clustering-and-diversity).

## Files and cost

- [Per-draw scores](data/corrected_20261222/v6/scores.csv), [means](data/corrected_20261222/v6/performance.csv),
  [word support](data/corrected_20261222/v6/support.csv), [similarity](data/corrected_20261222/v6/similarity.csv),
  [transfer](data/corrected_20261222/v6/transfer.csv), and [every penalty choice](data/corrected_20261222/v6/penalty_steps.csv).
- The corrected tables add a version that hides each word's whole family, in preparation for clustering pages by evidence.
- The original tables and [standalone draft](v6/view.R) are unchanged and show the shorter search.
- The [refit accounting](data/corrected_20261222/v6/accounting.csv) records 23.35 CPU-hours used of 24.96 reserved (94%).
