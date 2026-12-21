# A plain guide to the December 2026 democracy studies

Written 22 December 2026 as a readable companion to Astra's [author's notebook](README.md). Start here, and use the notebook to look up an exact setting, seed or file.

## The short version

- **The question.** If you hide the word *democracy* on a page, can a model tell from the other words that it was there? If it can, the words it relies on show what company *democracy* keeps in each decade.
- **The answer.** Yes, well above chance but far from perfectly.
- **The main historical result.** In the nineteenth century, *liberty* is one of the best clues that a page mentions *democracy*. By the end of the twentieth it has faded in all four models, while *freedom* is a strong clue in all of them.
- **The main caution.** The search for the best elastic-net setting almost certainly stopped too early. Check this before using the comparison between models, or the exact word lists, in the paper. See [Problems to fix first](#problems-to-fix-first).

## How a study works

1. **Collect books.** Take the English HathiTrust volumes that a search for the word returns, and group them by decade, from the 1700s to the 2010s.
2. **Split the books, not the pages.** Some books are used to train the model, some to tune it and some to test it. All volumes with the same catalogue record stay together, so a model is never tested on a book it has already seen.
3. **Label the pages.** A page is positive if the noun *democracy* occurs on it, and negative if not. *Democratic* and *democrat* don't count.
4. **Hide the word.** Remove *democracy* from the page. Related words such as *democratic* stay, except in checks that remove them too.
5. **Train and test.** The model learns which words mark positive pages, then ranks the pages of the unseen test books.
6. **Repeat.** Do this with five random samples of training books per decade. A word that is in the top 50 all five times is a more dependable finding than one that appears once.

From the 1830s on, each sample has 3,000 training books. Earlier decades have fewer, down to 20 in the 1700s, so treat results before the 1830s as tentative.

**What the label can't tell you.** It records that a word is on the page. It doesn't show what the author meant by it, or whether they approved.

### Reading the scores

The main score is **average precision**. It is high when the pages that contain the word are ranked near the top. Random ranking would score about the same as the share of positive pages, which averages 2% for *democracy* over the 1830s–2010s. The best models score about .27.

That share changes from decade to decade, and the score moves with it. Compare models within a decade. Don't read a rise or fall over time as a change in how coherent the concept is.

### The four models

| Model | What its word list shows |
|---|---|
| Elastic net | Words that raise the odds that *democracy* is on the page |
| Linear SVM | Much the same, calculated differently |
| Naïve Bayes | Words more common on *democracy* pages than on other pages |
| XGBoost (decision trees) | Words that help sort the pages **in either direction**, so a high-ranking word may signal that *democracy* is absent |

## What the studies found

### *Liberty* fades and *freedom* stays alongside *democracy*

This table shows how often each word is among the elastic net's top 50 predictors of *democracy*, out of five samples.

| | 1840s–1870s | 1910s–1940s | 1980s–2010s |
|---|---:|---:|---:|
| *liberty* | 5 of 5 in every decade | 5 of 5 in every decade | 0 of 5 in every decade |
| *freedom* | 0 of 5 in every decade | 5 of 5 in every decade | 5 of 5 in every decade |

The other models agree on part of this:

- **All four agree that *liberty* fades.** It is in every list from the 1840s to the 1870s. In the 1980s–2010s it is in 0 of 20 lists for the elastic net, 1 for naïve Bayes, 7 for XGBoost and 8 for the SVM.
- **All four agree that *freedom* is always present from the 1910s on.**
- **They disagree about *freedom* before that.** In the 1840s–1870s it is in all 20 naïve Bayes lists, 7 for XGBoost, 4 for the SVM and none for the elastic net. So "*freedom* arrived in the 1910s" is a result from some models, not a settled fact.

This is a change in which words best predict *democracy*. It doesn't mean that people stopped writing *liberty*.

The relationship also differs by direction. In the 1990s–2010s, *democracy* is in 51 of 60 top-50 lists for predicting *liberty*, but *liberty* is in only 8 of 60 lists for predicting *democracy*. (Those 60 lists are four models × five samples × three decades.)

### The vocabulary around *democracy* changes between decades

Two samples from neighbouring decades differ more than two samples from the same decade. This held in all 16 pairs of decades tested, from the 1850s on. The average difference was .446 between decades and .389 within them, on a scale from 0 (identical) to 1 (nothing in common). The gap is real but modest, and changes in the kinds of books digitised could explain part of it.

A model trained on one decade also gets worse at reading another as the distance grows. It keeps about 93% of its performance at 10–20 years, and about 66% at 100–160 years.

### A model trained for a specific context usually does better

On pages that mention, say, *Marx*, a model trained only on such pages usually beats a general model. This was true in 56 of 59 combinations of term and decade. The average gain was small (.019). It was largest for *socialism*, *equality* and *Tocqueville*, and close to zero for *church* and *class*.

### Different uses of *democracy* coexist, but the groups are fuzzy

Grouping books by the words around *democracy* gives recognisable clusters. In the 1860s, one is about Athens and Sparta and another is about American party politics. The clusters shift noticeably when some books are left out, so treat them as illustrations, not as a count of distinct meanings.

### Which model is best?

XGBoost has the highest average score for *democracy* (.270, against .258 for both the elastic net and the SVM). Its lead over the elastic net comes entirely from the nineteenth century:

| | XGBoost | Elastic net | SVM |
|---|---:|---:|---:|
| 1830s–1890s | .249 | .215 | .236 |
| 1900s–2010s | .282 | .283 | .272 |

For *liberty* and *freedom*, XGBoost and the elastic net are effectively tied. The first problem below could change all of these comparisons.

## Problems to fix first

### 1. The elastic net was probably stopped too early

The elastic net has a penalty that controls how many words it uses. The code tries 35 values, from strong to weak, and keeps the best. If the best is the last value tried, a weaker one might have been better still.

That seems to be what happened:

- In the tuning study, three versions of the model picked the same position on the list in **all 30** runs. The end of the list is the only plausible explanation.
- In the main study, 91 of the 95 runs for the 1830s–2010s chose the same position as the earlier version of the model.
- The unfinished v6 study records the position directly. The last value was chosen in 388 of its 540 single-word runs.

The saved results for the earlier studies don't record the position, so for them this is a strong inference, not a direct observation. None of the reports mention it.

**What it affects.** The elastic net's scores may be too low, which would exaggerate XGBoost's lead. Its word lists may be too short, and the preference for the .1 mixing setting needs rechecking. The conditional study used a similar search and didn't record positions either, so it needs the same check.

**What is safer.** The decline of *liberty* also appears in the three models that don't use this penalty.

**The fix.** Extend the list of penalties, save the position chosen, and rerun the elastic net. Astra has already written this check for v6 ([sensitivity.R](../v6/sensitivity.R)).

### 2. Set phrases distort the *liberty* and *freedom* lists

- *Degrees* is the first, second or third strongest elastic-net predictor of *freedom* in every decade from the 1950s to the 2010s. With *variance* also on the list, this is almost certainly the statistical term "degrees of freedom".
- *Statue* is in all five top-50 lists for *liberty* in every decade from the 1890s on. *Loan* and *bonds* appear from the 1910s to the 1940s, which suggests Liberty Loans and Liberty Bonds.

The data don't record word order, so the phrases are inferred. Decide how to handle them before interpreting these lists as evidence about political concepts. One option is to drop pages with obvious statistical vocabulary and see what changes.

### 3. Other limits

- **The same test books were used more than once.** The final comparison of the four models reuses test books examined in earlier studies. It isn't a fresh confirmation.
- **The kinds of books change over time.** No model controls for genre, place of publication or scanning quality.
- **The ranges on the charts are not confidence intervals.** They show variation across five overlapping training samples, tested on the same books.

## Which study is which?

| Study | What it asked | Read | Explore |
|---|---|---|---|
| Pilot | Does the approach work? | [PILOT.md](../PILOT.md) | |
| Confirmation | Does it hold on new books? Do models transfer between decades? | [CONFIRMATION.md](../CONFIRMATION.md) | |
| Stability | How many books are enough? (Answer: 3,000) | [STABILITY.md](../STABILITY.md) | |
| v2 | What changes across all 32 decades? | [DEMOCRACY_V2.md](../DEMOCRACY_V2.md) | |
| v3 | Which settings work best? Which contexts have enough data? | [DEMOCRACY_V3.md](../DEMOCRACY_V3.md) | |
| v4 | How do four models compare? Does context matter? | [DEMOCRACY_V4.md](../DEMOCRACY_V4.md), [contexts](../v4/contexts.md) | [v4 site](../data/v4_20261221/index.html) |
| v5 | What about *liberty* and *freedom*? | [DEMOCRACY_V5.md](../DEMOCRACY_V5.md) | [v5 site](../data/v5_20261221/index.html) |
| v6 (**unfinished**) | How do the three words compare on the same books? | [v6 notes](../v6/README.md) | [v6 draft site](../data/v6_20261222/index.html) |

If you open only one thing, open the v5 site. It includes the v4 results for *democracy*.

**About v6.** In v5 each word has its own set of books, so differences between words may come from the books. V6 fixes this by using the same books for all three words, in six decades. Its early results suggest that *liberty* and *freedom* share much more vocabulary with each other than either does with *democracy*, and that they have grown apart since the 1860s. Treat this as provisional until the penalty check has been run.

## What changed in the existing pipeline

The new studies run separately from the main `targets` pipeline, and the paper has not been updated. Some shared code did change:

- **Log loss was calculated backwards** for yes/no predictions. This is fixed, so log-loss figures from the July run are wrong.
- **Word selection could see the test pages.** It now uses training pages only.
- **Word weights at test time** now use the same vocabulary as the trained model.
- **Rāpoi settings** now use Apptainer, 8 standard workers instead of 25, and the `parallel` partition for large jobs. These haven't been tested end to end, so run the smoke test before a full build.

These are improvements, but they change functions the pipeline depends on. Expect the next full run to refit the predictive models, and expect some July results to change.

## Before using this in the paper

1. Rerun the elastic net with a longer list of penalties, then recheck the model comparison and the word lists.
2. Decide what to do about "degrees of freedom", "Statue of Liberty" and similar phrases.
3. Compare similar kinds of books across decades, for example by leaving out serials.
4. Read some of the actual pages behind the decline of *liberty* and the rise of *freedom*.
5. Replace any July figures affected by the fixes above.
