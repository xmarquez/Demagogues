# A plain guide to the December 2026 democracy studies

Written 22 December 2026 as a readable companion to Astra's [author's notebook](README.md). Start here, and use the notebook to look up an exact setting, seed or file.

## The short version

- **The question.** If you hide the word *democracy* on a page, can a model tell from the other words that it was there? If it can, the words it relies on show what company *democracy* keeps in each decade.
- **The answer.** Yes, well above chance but far from perfectly.
- **The main historical result.** *Liberty* is a common clue that a page mentions *democracy* until the 1940s. By the end of the twentieth century it has faded in all four models, while *freedom* is a strong clue in all of them.
- **The main correction.** The search for the best elastic-net setting stopped too early. I reran it with a longer search on 22 December. The change in *liberty* and *freedom* holds, but XGBoost's lead shrinks and one v4 finding, that models trained for a specific context usually do better, does not hold. See [The elastic net was stopped too early](#1-the-elastic-net-was-stopped-too-early).

The tables below use the corrected elastic-net results unless they say otherwise. The reports and the new website use them too. The older standalone pages in `data/` still show the original search.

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

### Where the books come from now

HathiTrust's research centre is closing, and its search no longer works. In its place there is a [corpus index](../corpus/README.md) of every word in 8.7 million English volumes, with separate indexes for French and German. It can say:

- which books contain a word, so a study of any word can now be set up
- how common the word is in each year, among all the books and not only those that mention *democracy*
- where the word first turns up in the collection, with doubtful dates marked.

The index counts words. It doesn't train or test any model, and the studies below don't depend on it. Its first use was to [redraw the paper's frequency figures](FREQUENCY_NOTE.md): the draft's figures counted books in every language, so its percentages are too low and its growth is exaggerated.

## What the studies found

### *Liberty* fades and *freedom* stays alongside *democracy*

This table shows how often each word is among the elastic net's top 50 predictors of *democracy*. Each period has four decades and five samples per decade, so the maximum is 20.

| | 1840s–1870s | 1910s–1940s | 1980s–2010s |
|---|---:|---:|---:|
| *liberty*, longer search | 11 | 19 | 0 |
| *liberty*, original search | 20 | 20 | 0 |
| *freedom*, longer search | 0 | 19 | 20 |
| *freedom*, original search | 0 | 20 | 20 |

The other models agree on part of this:

- **All four agree that *liberty* fades.** In the other three models it is in every list from the 1840s to the 1870s. In the 1980s–2010s it is in 0 of 20 lists for the elastic net, 1 for naïve Bayes, 7 for XGBoost and 8 for the SVM.
- **The elastic net is less sure about the nineteenth century.** With the longer search it brings in more rare words, such as *Thrasybulus*, and these push *liberty* down the list. Its top-50 lists for that period depend on the penalty chosen.
- **All four agree that *freedom* is almost always present from the 1910s on.**
- **They disagree about *freedom* before that.** In the 1840s–1870s it is in all 20 naïve Bayes lists, 7 for XGBoost, 4 for the SVM and none for the elastic net. So "*freedom* arrived in the 1910s" is a result from some models, not a settled fact.
- **On v6's shared books, the elastic net doesn't show *liberty* as a leading clue before 1940.** It is in 1 of 45 lists for the 1830s, 1860s and 1900s, and 6 of 15 for the 1940s. Those models had half as many training books. The early prominence of *liberty* therefore rests on the other three models.

This is a change in which words best predict *democracy*. It doesn't mean that people stopped writing *liberty*.

The relationship also differs by direction. In the 1990s–2010s, *democracy* is in 51 of 60 top-50 lists for predicting *liberty*, but *liberty* is in only 8 of 60 lists for predicting *democracy*. (Those 60 lists are four models × five samples × three decades.)

### The vocabulary around *democracy* changes between decades

Two samples from neighbouring decades differ more than two samples from the same decade. This held in all 16 pairs of decades tested, from the 1850s on. With the longer search, the average difference was .583 between decades and .544 within them, on a scale from 0 (identical) to 1 (nothing in common). The gap is consistent but small, and smaller than in the original search (.446 and .389). Changes in the kinds of books digitised could explain part of it.

A model trained on one decade also gets worse at reading another as the distance grows. With the longer search, it keeps about 92% of its performance at 10–20 years, 79% at 30–90 years and 63% at 100–160 years. The original search gave 93%, 80% and 66%. As with the other comparisons over time, changes in genre, scanning quality and the kinds of books collected could explain part of the drop.

### Training for a specific context mostly doesn't help

On pages that mention, say, *Marx*, does a model trained only on such pages beat one trained on a mix of pages? V4 said yes. With the longer search, the answer is mostly no.

| Specific model against shared model | Original search | Longer search |
|---|---:|---:|
| Combinations of term and decade where it scored higher | 56 of 59 | 27 of 59 |
| Average gain in average precision | .019 | .002 |
| Clearly better (95% range above zero) | 34 | 6 |
| Clearly worse (95% range below zero) | 1 | 17 |

The original search held the shared model back more than the specific one. Once both can use weaker penalties, they are about equal. A third model does slightly better than either: it shares its word weights but lets some of them change with the context. It beats the shared model in 49 of 59 cases, by .006 on average. The shared model still chose the last penalty in 7 of 59 cases, so it might gain a little more.

- **The exception is *Tocqueville*.** The specific model still does better by .034 on average, and clearly so in four of its six decades.
- **The 1860s keep some gains,** for *equality* and *freedom*.
- **Context still matters in another sense.** A model trained only on pages *without* the term does worse than the shared model in all 59 cases.

Removing every word beginning *democra-* gives the same picture (23 of 59, average gain .002).

### Different uses of *democracy* coexist, but the groups are fuzzy

Grouping books by the words around *democracy* gives recognisable clusters. In the 1860s, one is about Athens and Sparta and another is about American party politics. The clusters shift noticeably when some books are left out, so treat them as illustrations, not as a count of distinct meanings.

A later [trial on the 1860s](../diversity/README.md) grouped pages by the words that led each model to recognise *democracy*. Four different models found similar groups, including these two. But the groups depend on a few strong clue words, and nobody has read the pages yet, so they aren't established usages.

### Which model is best?

XGBoost has the highest average score for *democracy*, but its lead over the elastic net is small and comes entirely from the nineteenth century:

| | XGBoost | Elastic net, longer search | Elastic net, original | SVM |
|---|---:|---:|---:|---:|
| 1830s–1890s | .249 | .225 | .215 | .236 |
| 1900s–2010s | .282 | .287 | .283 | .272 |
| All 19 decades | .270 | .264 | .258 | .258 |

XGBoost now leads in 10 of the 19 decades instead of 14, and the elastic net in 6 instead of 2. On the separate set of test books used in v3, the scores are .283 and .279.

For *liberty* and *freedom*, XGBoost and the elastic net are effectively tied, with either search.

## Problems found

### 1. The elastic net was stopped too early

**Status: checked and corrected for v2–v5 and the confirmation study.** The original tables are kept, and the corrected ones are in `data/corrected_20261222/`.

The elastic net has a penalty that controls how many words it uses. The code tried 35 values, from strong to weak, and kept the best. In 92 of the 95 *democracy* runs for the 1830s–2010s, the best was the last value tried. The conditional study tried 28 values and had the same problem in almost every case.

I refitted the models with 30 more values at the weak end (24 more for the conditional study). The first part of each new search is the original search, and it gave back the published result in all 1,362 fits that could be compared. The best value was usually 1–8 steps past the old end. From the 1830s on, no single-model run stopped at the new end. A few sparse decades before 1820 still do, which is another reason to treat that period as tentative.

| Finding | After the longer search |
|---|---|
| *Liberty* fades, *freedom* stays | **Holds**, but *liberty* is less prominent in the nineteenth century |
| Neighbouring decades differ more than samples from one decade | **Holds** in all 16 pairs, with a smaller gap |
| The .1 mixing setting is best | **Holds** in all 30 tuning runs, though the three settings score almost the same |
| XGBoost scores highest for *democracy* | **Weaker**: a lead of .006, not .012, and none after 1900 |
| Word lists | **Mostly stable**: 44 of the top 50 words are shared on average for *democracy*, 46 for *freedom* and 47 for *liberty*. For *democracy*, the models use between 1.4 and 4.6 times as many words, depending on the decade |
| Models read distant decades less well | **Holds**, and the drop is slightly larger |
| Larger training samples help | **Holds** in all 13 decades, though the 1800s gain could be zero |
| Models for a specific context do better | **Does not hold**, except for *Tocqueville* |

**Not rechecked:** the pilot and stability studies, which compared sample sizes with the short search and which I left as they were. V6 has had [its own refit](../DEMOCRACY_V6.md). The book clusters don't use this penalty.

The [code and instructions](../penalty/README.md) are in `penalty/`, and the result tables are in `data/penalty_20261222/`. The run used 15.9 CPU-hours of the 20.2 it reserved (79%). The confirmation study, including the test between decades, was a second run of 0.85 CPU-hours out of 1.03 (83%). It gave back all 62 published fits and all 338 published scores between decades before anything was corrected.

### 2. Set phrases distort the *liberty* and *freedom* lists

- *Degrees* is the first, second or third strongest elastic-net predictor of *freedom* in every decade from the 1950s to the 2010s, with either search. With *variance* also on the list, this is almost certainly the statistical term "degrees of freedom".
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
| v4 | How do four models compare? Does context matter? | [DEMOCRACY_V4.md](../DEMOCRACY_V4.md), [contexts](../v4/contexts.md) | [Conditional page](../docs/conditional.html), [original v4 site](../data/v4_20261221/index.html) |
| v5 | What about *liberty* and *freedom*? | [DEMOCRACY_V5.md](../DEMOCRACY_V5.md) | [New site](../docs/index.html), [original v5 site](../data/v5_20261221/index.html) |
| v6 | How do the three words compare on the same books? | [DEMOCRACY_V6.md](../DEMOCRACY_V6.md) | [v6 draft site](../data/v6_20261222/index.html) (original search) |
| Authority | What about *authority*, *authoritarian* and *authoritarianism*? | [AUTHORITY.md](../AUTHORITY.md) | [New site](../docs/index.html#view-authoritarianism) |
| Related words hidden | Do the v4 and v5 results depend on words like *democratic*? (Answer: the change from *liberty* to *freedom* doesn't) | [families](../families/README.md) | "Related words" on the [new site](../docs/index.html) |

If you open only one thing, open the [new site](../docs/index.html). It includes the v4 results for *democracy*.

**About v6.** In v5 each word has its own set of books, so differences between words may come from the books. V6 fixes this by using the same books for all three words, in six decades. *Liberty* and *freedom* are predicted by more similar words than either shares with *democracy*, and they have grown apart since the 1860s. From the 1940s on, *democracy* is closer to *freedom* than to *liberty*. All three results hold with the longer penalty search, though the drift between *liberty* and *freedom* is about half as large as it first looked.

## What changed in the existing pipeline

The new studies run separately from the main `targets` pipeline, and the paper has not been updated. Some shared code did change:

- **Log loss was calculated backwards** for yes/no predictions. This is fixed, so log-loss figures from the July run are wrong.
- **Word selection could see the test pages.** It now uses training pages only.
- **Word weights at test time** now use the same vocabulary as the trained model.
- **Rāpoi settings** now use Apptainer, 8 standard workers instead of 25, and the `parallel` partition for large jobs. These haven't been tested end to end.
- **The pipeline can't be run on HathiTrust books for now.** It still looks for books through the closed services, so it stops with an error. [HPC.md](../HPC.md) says what to change first.

These are improvements, but they change functions the pipeline depends on. Expect the next full run to refit the predictive models, and expect some July results to change.

## For the next refit

**Save signed values from XGBoost.** Its word lists use gain, which shows how much the model relies on a word but not whether the word points towards or away from the target. The fits behind the website saved only gain, so adding a direction means refitting. It isn't worth a refit on its own, unless the paper comes to lean on XGBoost's individual words. When those models are next refitted for another reason:

1. **Keep gain** as the measure of reliance, so the new lists can be compared with the current ones.
2. **Add SHAP values.** These split a page's score into a positive or negative contribution from each word, and the contributions add up to the score. Use pages from books the model wasn't trained on. For each word, save the average contribution over the pages where it appears, the number of those pages, and the share of them where the contribution is positive. The share matters because the same word can point both ways in different company.
3. **Report absent words separately.** XGBoost also gives credit for words that are *not* on the page.
4. **Save the fitted models** in `exports/`, so that later questions don't need another refit.

`fit_tree()` in `diversity/evidence.R` already calculates SHAP values and checks that they add up to the score. Put the new version in a new folder and leave `v4/tree.R` as it is, because finished studies depend on it.

**How much this matters now:** probably little for *democracy*. In five decades checked (1830s, 1860s, 1900s, 1950s and 2000s), about 3 to 6 of XGBoost's top 50 words had negative weights in both the SVM and naïve Bayes. They held about 3.5% of the top 50's gain, and most were forms of *to be*. This is a rough check, since XGBoost may use those words differently.

## Before using this in the paper

1. Decide how to describe the nineteenth-century link between *liberty* and *democracy*, since the elastic net doesn't support it on v6's books.
2. Decide what to do about "degrees of freedom", "Statue of Liberty" and similar phrases.
3. Compare similar kinds of books across decades, for example by leaving out serials. The corpus index marks them.
4. Read some of the actual pages behind the decline of *liberty* and the rise of *freedom*.
5. Replace any July figures affected by the fixes above.
6. Decide whether to use the [redrawn frequency figures and revised passage](FREQUENCY_NOTE.md).
