---
title: "How the democracy study works"
subtitle: "Author’s notebook · December 2026 · Four readers and conditional prediction"
lang: en
---

# Start here

**22 December 2026 update.** [Explore democracy, liberty and freedom](../docs/index.html) · [Compare samples and results](../DEMOCRACY_V5.md) · [Edit the expanded site](../v5/README.md). The examples below refer to the original democracy study. Its elastic-net scores, word rankings and conditional results now come from a [longer penalty search](../penalty/README.md), in [corrected tables](../data/corrected_20261222/). The other readers are unchanged. The original tables and standalone pages are preserved.

[Open the original standalone page](../data/v4_20261221/index.html) · [Decade spreadsheet](decades.csv) · [Website editing guide](#website) · [Related worksets](#expansion) · [Audit script](audit.R)

**The question the code can answer** — Given the other words on a page of a volume retrieved for *democracy*, how high would a reader rank that page as a likely place to find the noun? A page can discuss popular government without using this word. A positive could come from a title, quotation or index. Nothing in the label records meaning, endorsement, or speaker.

**A useful reading order** — Trace [one 1940s fit](#example), then [one Marx comparison](#marx). The first varies the reader on the same set of pages. The second varies where a single kind of reader learns its weights. Both give a way to investigate the “models as readers” idea in the draft. Keep the two sets of results separate.

| Which question? | Evidence to use | Boundary |
|---|---|---|
| Which reader predicts best, and which words recur? | [v4 four readers](../DEMOCRACY_V4.md), 32 decades × 5 draws × 4 readers | 640 evaluations. Same v2 assessment books in each decade, already examined. |
| Why these settings? | [v3 study 3A](../DEMOCRACY_V3.md), six decades, 1,200 new assessment volumes | Tuning evidence. Only some settings changed per draw in v4. |
| Does a context-specific fit help? | [v4 conditional study](../v4/contexts.md), following the v3 feasibility census | 59 cases × 4 elastic-net specifications × 2 masks = 472 evaluations. Different splits and features. |
| How stable is the vocabulary? | [Stability](../STABILITY.md) and [v2](../DEMOCRACY_V2.md) | Earlier elastic net with a different penalty mixture. Includes disjoint controls and adjacent decades. |
| Can distinct usages coexist within a decade? | [Confirmation and clustering](../CONFIRMATION.md) | Earlier volume-level analysis. No cluster labels enter v4. |

Use the saved CSVs as the numerical record. The interactive site rounds values. These notes are organized as checks, definitions and examples for drafting. The existing manuscript and its generated figures follow an earlier design.

# What is in the sample? {#sample}

## From an index hit to an observation

1. **Retrieval.** Frozen July 2026 English *democracy* workset, 32 windows from 1700–09 through 2010–19. A year in a table is the start of a decade. The archived query objects have volume IDs and matching page counts. Summing the raw democracy counts across the 32 slices gives 2,224,143 volume–decade rows. No ranking by hit count in the v2 draws, no new Bookworm query, no added terms. See the [search definition](../config/features/democracy.yml) and [archived slice exporter](../worksets/democracy.R).
2. **Catalogue.** Join by `htid` to `hathi_full_20230101.txt.gz`. Keep `lang == "eng"`, `rights_date_used` in the query decade and a first four-digit year in the imprint no later than that date. Missing imprint years fail. See [ingest in _targets.R](../_targets.R) and the [independent filter](../worksets/catalog.py). The dating rule can admit reprints. A date here need not be the date of composition or the first edition.
3. **Sampling unit.** An HTID identifies a digitized volume. An `ht_bib_key` can cover several volumes. Keep a bibliographic record together across roles and decades. Different keys can still cover related editions, authors or similar text. A record is an imperfect guard against textual overlap.
4. **Observation.** One page, identified internally by volume and sequence. Read body token counts with part-of-speech (POS) tags from the March 2020 HathiTrust Extracted Features cache. The models have no sentence order or word distances. Page scores give more influence to volumes that contribute more pages.

## Denominators to keep separate

| Level | Count | What is counted once |
|---|---:|---|
| Catalogue-eligible frame | 1,560,224 volumes | 889,402 distinct bibliographic keys. All have a key in this snapshot. |
| Selected across all roles | 236,183 volumes | 221,093 keys. Count the union over five draws. |
| Training union | 228,472 volumes | 213,382 keys. Multiple volumes can represent one key across draws. |
| Calibration | 2,890 volumes selected | 1,005,964 scorable pages, including 16,121 positives. |
| Test | 4,821 volumes scored | 1,657,275 scorable pages, including 26,108 positives (1.575%). |
| All selected volumes before negative sampling and feature filtering | 77,059,018 eligible pages | 1,488,442 positive pages. Includes all three roles. |
| Rows written to main matrices | 8,264,907 pages | Training after sampling, plus calibration and test after feature filtering. |

**What kind of “books”?** I matched the selected HTIDs back to the catalogue. Of 236,183 volumes, 222,318 are coded `BK` (94.1%), 13,733 `SE` (serials, 5.8%) and 132 other (`MP` 42, `MU` 87, `VM` 3). The test set contains 4,566 BK and 255 SE. The full frame has 347,176 SE volumes (22.3%). Grouping and sampling by record changes the mix substantially. The design also gives different periods different sampling fractions. Avoid describing the draw as a uniform sample of English books or a census of political writing.

**Two useful checks on composition.** Compare `selected_SE / selected_vols` across decades in the [ledger](decades.csv). For a country comparison, decode the catalogue place fields first. The two most frequent raw place codes are `nyu` (56,730) and `enk` (46,041), with `xx` (18,380) also common. Publication place is not author nationality. The main models have no genre, place, serial or OCR-quality controls.

## How the records were drawn

- **Three inherited decades.** 1860s, 1940s, 1990s. [Confirmation](../confirm/draw.R) excluded pilot IDs and keys, took one random representative per key and assigned 200 test and 120 calibration volumes per period (seed 20261221). [Stability](../stability/draw.R) kept those held-out sets, excluded all confirmation holdouts and pilot records from its training pool, assigned cross-period keys to the earliest eligible anchor and drew five sets of 3,000 (seed 20261222). V2 reserved all selected anchor keys before making other draws. Earlier confirmation training records could recur.
- **Other 29 decades.** [v2_design()](../v2/design.R) uses [settings](../config/runs/democracy_v2.yml) with seed 20261224. Drop empty keys and reserved anchor keys. Allocate remaining cross-decade keys to their earliest eligible non-anchor period. For `n` available keys reserve `min(200, max(1, floor(n/5)))` for test and `min(120, max(1, floor(.12*n)))` for calibration. Randomly sample these keys without replacement, then one random volume per key.
- **Cap.** Choose the largest of 10, 20, 40, 80, 150, 300, 500, 1,000, 1,500, 2,000, 3,000 that fits within 80% of the remaining keys. In each draw, shuffle candidate volumes, take the first per key, then sample the required number of those representatives without replacement. A further draw can repeat the key or volume. Unequal numbers of volumes per key do not give a key extra slots within a draw.
- **Bookkeeping.** `exports/v2-20261220/design/draw-YEAR.tsv` lists distinct selected volumes and roles. `members-YEAR.tsv` gives training membership and order within repetitions 1–5. The saved lists define the sample more precisely than seeds alone. The training draws overlap. Neither five independent test sets nor five folds are implied.

| Decades | Training volumes selected per draw | Calibration / test |
|---|---:|---|
| 1700s–1720s | 20 | 7 / 11–13 |
| 1730s–1740s | 40 | 10–11 / 16–19 |
| 1750s–1770s | 80 | 20–31 / 34–52 |
| 1780s, 1790s | 150, 300 | 37 / 63 and 99 / 166 |
| 1800s, 1810s, 1820s | 500, 500, 1,500 | 120 / 200 |
| 1830s–2010s | 3,000 | 120 / 200 |

**Selected versus contributing.** Across the 95 large draws, 2,969–2,995 volumes supplied rows per draw (median 2,987). Training pages range from 42,121 to 114,847. Holding the volume cap fixed still leaves variation in information available to a reader. The 1700s have just 23 positives among 4,827 test pages from 11 volumes. The 1720s have 19 among 6,060.

**Why 3,000?** [Confirmation](../CONFIRMATION.md) tested size and negative sampling. [Stability](../STABILITY.md) compared nested 2,000 and 3,000 sets with up to three negatives per positive across ten decades. Average precision rose from .2713 to .2761. Disjoint training draws gave more consistent positive weight distributions at 3,000. That supports the cap for word comparisons. It does not establish an optimal sample size.

# From a volume to a sparse matrix {#pages}

Read [pages(), features(), extract()](../pilot/extract.py) first. V2 calls them from [its shard wrapper](../v2/extract.py). V4 reuses the resulting matrices for the four readers.

1. Find the compressed JSON by HTID and check the internal identifier. The analysis uses cached files only. Keep pages with `calculatedLanguage == "en"` and `sentenceCount >= 3`. Read `body.tokenPosCount`. The language and sentence tests apply to the page, while the token test uses the body.
2. Label **1** if a token lowercases to exactly `democracy` with positive count under `NN`, `NNP` or `NNS`. Otherwise label **0**. Multiple hits still make one positive. *Democracy* tagged NNP qualifies. *Democracies*, *democratic* and *democrat* alone do not. Mis-tagging can change the label.
3. Within **each training volume**, retain all positive candidates. Shuffle negatives with the HTID as Python random seed and take at most three per positive. A volume with two positives and 100 negatives supplies at most eight pages. With no positives, it supplies none. A repeated volume gets the same negatives. Calibration and test retain both classes at their observed proportions, subject to the feature check.
4. Strip exact `democracy` under **every** POS. Require an alphabetic token of at least two characters and a positive count under a tag starting `NN`, `VB` or `JJ`. Lowercase both spelling and tag, sum counts per pair. For example, `state_nn` and `state_vb` remain separate. No stemming, lemmatisation, stop list or broad family removal here. A related form such as `democratic_jj` can carry predictive signal.
5. Discard a page with no such features, after sampling and before building the vocabulary. There is no replacement draw. A surviving page can still become all zeros after vocabulary restriction. `tier == 0` means positive. Both negative tiers enter v4.
6. [matrix.py](../pilot/matrix.py) writes row metadata (`.tsv`), feature names (`.vocab`) and interleaved column IDs and counts (`.bin`). [read_period()](../pilot/read.R) reconstructs the sparse matrix and joins roles. [v2_load()](../v2/fit.R) checks page IDs and shard counts. A shared storage dictionary across roles does not select the modelling features.
7. [v4/run.R](../v4/run.R) takes one training draw. [pilot_vocab()](../R/pilot_validation.R) sorts features with nonzero training counts by total token count, breaking ties by name in radix order. Keep up to 60,000 in preparation, then up to 30,000 in all four fits. Hold the columns and order fixed for calibration and test. Each draw and decade can have a different vocabulary.

**Selection consequence.** The comparison is between pages within a set of volumes retrieved for the word. A catalogue hit can fail the body, POS or page tests. The observed test prevalence is conditional on this retrieval and filtering. It cannot estimate the proportion of all English-language pages mentioning democracy.

# How each reader works {#models}

Each reader gets the same training page IDs, labels and initial feature columns for a given decade and draw. Input weighting differs. A comparison of predictive performance therefore compares the **whole recipe**, including representation. The implementation is in [linear.R](../v4/linear.R), [tree.R](../v4/tree.R) and [v2/model.R](../v2/model.R). The v2 YAML alone gives the wrong alpha and tree settings for v4.

## Elastic-net logistic regression · `elastic`

- **Input.** Positive pointwise mutual information (PPMI). Let `c` be the count of a word–tag pair, `L` the sum of retained counts on the page and `p` its relative token frequency over the retained training matrix. For a nonzero count, use `max(0, log10((c/L)/p))`. Otherwise use zero. A term ten times as frequent on this page as in training gets 1, a term no more frequent than expected gets 0. Calibration and test pages use their own lengths and the training frequencies. See [dfm_ppmi_worker()](../R/dfm_functions.R).
- **Fit.** A weighted sum plus an intercept gives log odds. The logistic function converts it to a probability on the training scale. Penalizing the absolute sizes of coefficients can set some to zero. Penalizing their squares shrinks and shares weight among correlated predictors. In `glmnet`, alpha .1 gives more emphasis to the squared penalty. Default predictor standardization applies in this main study.
- **Choice in each draw.** Request 65 values of penalty strength lambda. The first 35 run down to .04 times the path maximum, as in the original search, and 30 weaker ones continue at the same spacing. The original search chose its last value in 92 of 95 large-sample fits. Choose the first highest calibration AP along the path. There is no ten-fold cross-validation. The chosen lambda is `step` in the score file.
- **Word map.** Positive coefficients on the PPMI scale. A positive weight raises the fitted log odds with other transformed features held fixed. A raw extra token also changes page length and potentially the other PPMI values.

## Linear support vector machine · `svm`

- **Input.** The same PPMI, with each nonzero page vector divided by its Euclidean length. A page’s relative mix matters. A zero vector remains zero.
- **Fit.** Learn a separating hyperplane. Penalize large weights and squared shortfalls from the desired separation margin. LiblineaR 2.50-2, type 1 (L2-regularized, squared-hinge SVM, dual solver), cost .1, bias feature 1, tolerance .01, no class weights. Cost sets the weight given to margin violations.
- **Score and map.** The signed margin is the weighted sum plus bias, oriented toward the positive class. The code checks its sign against solver classifications on calibration pages. Larger means more evidence for the positive class. The map keeps positive components of the normal vector. A margin is in solver units and requires a separate probability mapping.

## Multinomial-style naïve Bayes · `bayes`

- **Input.** Replace each positive count by `1 + ln(count)`, leaving zero alone. Repetition within a page has diminishing weight. This is a custom sparse implementation.
- **Fit.** Sum transformed counts separately on positive and negative pages. Add .1 to every feature in each class. Divide by that class’s smoothed total, yielding two distributions `p+` and `p−` over the feature vocabulary. The smoothing prevents infinite evidence for a feature seen in just one class.
- **Score.** Begin with the log odds of a positive in the **sampled training pages**. Add the transformed count times `ln(p+/p−)` for each feature. Treating features as independent evidence given class can count correlated words several times.
- **Word map.** Use positive values of `p+ − p−`. This gives more prominence to features with substantial mass. A very rare feature could have a huge ratio and tiny difference. The private result saves the log ratios separately in `nb_log`. These distributions concern weighted tokens within a class. They are distinct from the chance of a positive page given a word.

## Gradient-boosted trees · `tree`

- **Input.** Sparse raw counts, passed to XGBoost 3.1.2.1. Unstored entries follow learned default branches. No PPMI or row normalization.
- **Fit.** Each successive tree makes a small correction to the ensemble’s log odds. A split can be useful only in the presence of another feature. Binary logistic objective, histogram tree method, depth limit 7, learning rate .025, row subsampling .8, columns per tree .3, L2 penalty .5, minimum child weight 1. The last quantity is a minimum sum of curvature weights in a child.
- **Stopping.** At most 600 rounds, patience 35 on validation `aucpr`. Use trees 1 through the first maximum, inclusive. The chosen round appears in `step`. Median 372 rounds, range 5–600. Eighteen of 160 fits selected the ceiling. There could still be scope to improve those fits. XGBoost’s internal PR-area stopping statistic and the reported AP use different calculations.
- **Word map.** Relative gain from splits on the feature, restricted to the selected trees. **Unsigned.** A word that helps identify negatives can rank highly. The map alone cannot show that *more* of that word favours a positive.

# Where tuning took place {#tuning}

**Study 3A** used the 1860s, 1900s, 1920s, 1940s, 1970s and 1990s. It reused the v2 training draws and 120 calibration volumes per decade. [reserve.R](../v3/reserve.R) excluded the keys in the pilot, confirmation and v2 draws, shuffled the remaining volume rows, retained one per key, then took 200 per decade (seed 20261227). This reserve had 8,418 positives in 404,476 scorable pages. It is separate from the v4 assessment sets. Unlike the main draw, first appearance in that shuffled reserve can favor keys with more volumes.

**Two levels of search.** [run.R](../v3/run.R) prepares a small screen using the first 500 volumes of draw 1 and 10,000 features for each decade. [select.R](../v3/select.R) averages calibration AP equally over six periods for the SVM and tree screens. Full comparisons use five 3,000-volume draws in each of the six periods. All choices below concern this workset. Transporting them to other periods or terms is an empirical choice.

| Reader | What was tried | What carried through to the 32-decade study |
|---|---|---|
| Elastic net | At full size choose lambda separately for each alpha in .1, .5, .9, then compare calibration AP. [90 paths](../data/v3_20261220/choices.csv), later [extended](../data/penalty_20261222/fits.csv) | .1 won all 30 draws. Fix alpha .1 and reselect lambda per draw. The best alpha was the lower edge tested. |
| SVM | 4 row-normalized representations (raw, binary, TF–IDF, PPMI) × 2 types (1 and 5) × 2 balancing rules (none or inverse class frequency) × 5 costs (.001, .01, .1, 1, 10). [80 settings per decade](../data/v3_20261220/screenS.csv) | The best of each type used PPMI and cost .1. L1 used class balancing. L2 did better on the full reserve comparison and became the single SVM in v4. No new cost search. |
| Bayes | Raw, binary or log counts × smoothing .001, .01, .1, .5, 1 or 5 × 5k, 15k, 30k or 60k features × ordinary or L1-normalized class log weights (the code’s complement option). [144 settings per full draw](../data/v3_20261220/nb.csv) | 16 binary and 14 log winners, 28 with smoothing at most .1. V4 deliberately fixes log counts, .1 smoothing, 30k cap and ordinary weights. That precise combination won **once** in 30. It keeps a common recipe across time. |
| XGBoost | [30 combinations](../data/v3_20261220/screenX.csv) including two fixed recipes and 28 seeded combinations. For screening, cap 120, patience 15. Compare selected models by calibration AP. | Setting 5 ranked first. Full runs also tested extending the old recipe to 600 rounds and patience 35. Carry the selected alternative and longer path to v4. Reselect round per draw. |

**Where to inspect the search.** [tree_grid()](../v3/methods.R) uses seed 3531. Its randomized rows combine depths 3/5/7/9, rates .025/.05/.1, row fractions .5/.8/1, column fractions .3/.6/1, penalties .5/2/10 and child weights 1/5/20. The original depth-6 recipe and a depth-4 alternative are additional fixed rows. See [tree paths](../v3/tree.R), [SVM transformations](../v3/linear.R) and [full comparisons](../v3/full.R).

**Evidence from the [v3 reserve](../data/v3_20261220/performance.csv), mean AP.** Original trees .2623, longer path .2768, selected recipe .2827. The old 180-round, patience-15 result was reconstructed on the longer baseline path. Elastic net .2760 at alpha .5 and .2794 after selection, both with the longer penalty search. SVM L1 .2499, L2 .2607. Raw add-one Bayes .1765, per-draw selected Bayes .1893. The latter is a different procedure from the fixed v4 Bayes recipe.

**Independence check.** Calibration books governed the search, then the reserve helped evaluate and choose recipes. V4 returned to the previously studied v2 test sets for a matched historical comparison. Neither comparison establishes independent prospective validation of every final v4 decision.

# How to read the evidence {#evidence}

## From a score to a performance number

[Evaluation wrapper](../v3/methods.R) · [v2_score()](../v2/model.R) · [pilot_cutoff()](../R/pilot_validation.R) · [aggregation](../v4/report.R)

- **Ranking.** Rank all test pages for that draw, high score first. At each distinct score include all ties. Average precision (AP) sums precision at each such cutoff times the increase in recall there. A score that ties every page gives AP equal to prevalence. ROC AUC measures positive–negative ordering, counting a tie as half. Both use the original scores. AP .270 is neither 27% correct nor the fraction of all pages containing the noun.
- **Decisions.** Precision is the fraction of predicted positives correct. Recall is the fraction of actual positives found. F1 is their harmonic mean, `2TP / (number predicted positive + number actually positive)`. Pick the **highest** raw cutoff among ties for best calibration F1. Apply `score >= cutoff` on test. Thresholds use reader-specific units.
- **Probability quality.** Fit a separate logistic regression of the label on one calibration score with intercept and slope. Use raw SVM margin and Bayes log odds, or take the logit of elastic/tree probabilities clipped to [0.0000001, 0.9999999]. Apply to test scores for Brier error (mean squared probability error) and log loss (mean negative natural log of the probability assigned to truth, floored at 1e−15). Lower is better. This corrects for sampled training prevalence and score scale. All 640 mapping fits reported convergence. Calibration also helped choose models and thresholds.
- **Aggregation.** Average five scores per reader and decade, then average decades equally for a summary. Never stack the page counts from those fits to calculate sample size. The AP min–max is variability over five overlapping training draws on fixed test books. It is not a confidence interval.

## Numbers to retrieve

| Reader | AP, 19 large decades | F1 | ROC AUC | Log loss | AP leads out of 19 | AP, all 32 |
|---|---:|---:|---:|---:|---:|---:|
| XGBoost | .2700 | .3232 | .8941 | .0699 | 10 | .2375 |
| Elastic net | .2642 | .3228 | .8975 | .0700 | 6 | .2422 |
| Linear SVM | .2584 | .3189 | .8903 | .0707 | 3 | .2516 |
| Naïve Bayes | .1598 | .2335 | .8445 | .0806 | 0 | .1803 |

- The F1, ROC AUC, loss and win counts above refer to **1830s–2010s**. These 19 periods include 23,093 positives on 1,228,618 test pages. Equal weighting over 32 gives the small early periods considerable influence and changes the AP leader. Report the choice of weighting alongside any claim about the best reader.
- Always predicting absence would give 98.42% accuracy over all test pages. The overall pooled positive fraction is 1.575%. A decade-specific benchmark is better for reading the plot. Prevalence ranges from .314% in the 1720s to 4.047% in the 2000s. Even if reader quality were stable, changing prevalence could move AP.
- Start with matched differences by decade. Inspect the spread of the five paired per-draw differences in [scores.csv](../data/corrected_20261222/scores.csv), particularly when means are close. Treat these as descriptive. The website has no paired test-book intervals for the four readers.

## What one tile measures

1. For a reader and draw, keep positive feature weights (all split gain for trees). Drop negative components **before** combining POS variants. In the combined view, a +.6 noun and a −.3 verb add .6 to the spelling. Noun, verb and adjective views do the same operation within their own tag family.
2. Divide by all retained mass in that view. Rank spellings descending, break ties lexically, keep up to 50. A POS-specific ranking is recomputed, so a verb outside the combined top 50 can lead the verbs. See [rankings.csv](../data/corrected_20261222/rankings.csv).
3. Across draws, `draws` counts listings, `median_rank` uses listed appearances only and `mass` sums the listed shares divided by **five**. An unlisted draw contributes zero to displayed share. Order by recurrence, lower median rank, larger mean share, then spelling. See [support.csv](../data/corrected_20261222/support.csv).
4. An empty tile means no top-50 appearance. Possibilities include a feature outside the vocabulary, a negative or zero weight, or rank 51. A blank cannot establish absence in the corpus. Weight shares from different readers have different denominators and meanings.

## Trace a 1940s fit {#example}

- **Identify the run.** Year 1940, draw 1, reader `elastic`. From 77,381 frame volumes, 13,227 distinct training volumes were selected across draws. The first draw selected 3,000 and 2,987 supplied 102,376 training rows, 26,429 positive. Calibration had 1,134 positives in 36,184 pages. Locate these inputs in [v2 metrics](../data/v2_20261220/metrics.csv) using `primary & !mask & engine == "elastic" & year == 1940 & rep == 1`. Use the corrected tables for the new fit’s scores.
- **Selection and test.** Lambda .02652, calibration AP .33037, F1 threshold .39996. The 200 test volumes supplied 54,521 pages, 1,709 positives (3.13%). AP .32569, precision .34563, recall .43300, F1 .38442. The [website point](../data/corrected_20261222/performance.csv) averages all five AP values, giving .33096.
- **Follow liberty.** Select 1940s, Elastic net, All types. Its ranks in the first four draws are 32, 27, 37 and 27, and it misses the top 50 in the fifth. The tile shows 4/5, median rank 29.5 and mean share .319% before display rounding. In the 1980s the same spelling appears in 0/5 elastic, 2/5 SVM, 1/5 Bayes and 5/5 tree lists. *Freedom* appears 5/5 for all four then. Check whether splits exploit absence, genre or proper names before giving these differences a semantic interpretation.

# Conditional prediction {#conditional}

## What is held fixed?

For a term such as *Marx*, every reader in this comparison is evaluated **only on unseen pages containing Marx**. The outcome remains the noun *democracy*. The experiment varies the training context and the allowed coefficients. A page with Marx and no democracy is a negative here. This is a different question from predicting Marx or comparing ideological groups.

- The [v3 feasibility census](../v3/pages.py) looked for [30 terms](../v3/terms.csv) on all eligible pages of the six v2 decades, including negatives previously discarded. Its 77,708 volumes include the original calibration and test sets. [Feasibility results](../data/v3_20261220/feasibility.csv) led to a new partition.
- [v4/design.R](../v4/design.R) keeps only the **union of v2 training volumes** in those decades. This leaves 75,788 volumes from 72,764 keys, 23,183,991 eligible pages and 506,161 noun-positive pages. Neither the v2 holdouts nor the v3 reserve enter. This is one repartition of the union, without the five repetitions of the main study.
- The ten terms actually fitted are **Marx, Aristotle, Tocqueville, liberty, freedom, equality, class, socialism, education and church**. Exact case-insensitive body token presence, any POS. A mention of *Marxist* alone does not qualify. Terms can overlap on a page. These are exploratory choices from the census.
- Assign entire records within a decade, seed `437 + year`. Floor one fifth each to calibration and test, remaining records to training. Across the six decades this gives 43,662 / 14,551 / 14,551 keys and 45,493 / 15,143 / 15,152 volumes, respectively. Reuse the allocation for all ten terms.
- In [design.csv](../data/v4_20261221/design.csv), role 1 is training, 2 calibration and 3 test. Each row partitions the same underlying role’s pages into **A** both, **B** context alone, **C** democracy alone and **D** neither. For totals, choose one term before adding A+B+C+D. A record can contribute to multiple cells.
- Require **each** cell to contain at least 100 pages from 50 keys in training and 20 pages from 10 keys in **each** held-out role. Up to 100 allocations were allowed. Split 1 worked for all 59 supported cases. Only two records had joint pages for Marx in the 1860s. No model was fitted there. The thresholds screen feasibility and do not guarantee statistical power.

## How the arms are built

[context.py](../v4/context.py) reopens the EF files. For each year it reads 32 shards and packs ten context pools plus a background pool. A bit per context marks all the terms present on the page. [conditional.R](../v4/conditional.R) uses these flags to sample and fit.

1. **Context present.** Keep all training A pages. To reduce storage, randomly retain B pages with probability `min(1, 4A/max(1,B))`, then sample without replacement up to 3A of the retained negatives. Here the cap is across the context arm, unlike the per-volume rule in the main study.
2. **Context absent.** Start with all training positives and a random 8% of training negatives. Exclude pages containing the chosen term. Sample C and D without replacement to match the **numbers of positives and negatives** in the first arm. The two arms may share books. There is no matching by author, book, genre or page length. Each pooled model sees twice the rows of either single arm.
3. **Features.** Presence/absence of alphabetic noun, verb and adjective spellings, length at least two, lowercase, POS variants combined. Drop exact democracy at extraction. Order by pooled training page frequency, take the first 10,000 spellings, then exclude the condition, terms on fewer than five pages and, in the masked pass, everything starting `democra`. No backfilling. A featureless page still gets an intercept score. The vocabulary sees both arms even for a single-arm fit.
4. **Reproducibility.** Python uses `"v4-" + HTID`. R uses `317100 + index` with a zero-based term index times six plus the zero-based decade index. Both masks reuse the extracted pools and seeds. Masking changes the predictors only. It leaves the outcome, eligibility and sample fixed. Related forms of the condition such as *Marxist* may remain.

## The four specifications

All four use binomial elastic net with alpha .1, binary inputs, `standardize = FALSE`, up to 52 lambdas. The first 28 run down to .025 times the maximum, as in the original search, and 24 weaker ones continue at the same spacing. Each fit selects the first best AP on the **same context-present calibration pages**, even the fit trained on context-absent pages. Rank by raw linear score on all A+B test pages.

| ID in output | Training | What to compare |
|---|---|---|
| `absent` | C and sampled D | Can weights learned away from this context travel to it? The tuning stage still sees context pages. |
| `separate` | A and sampled B | What if this reader learns only from pages like the test pages? |
| `pooled` | Both arms with shared slopes and an unpenalized context flag | Reference for every delta. The flag permits a shift of intercept, constant across the test pages. |
| `interaction` | Pooled plus word × flag terms with penalty factor 2 relative to 1 on shared slopes | Can selective changes improve ranking? For context pages the effective slope is the shared slope plus the adjustment within this fit. |

**Interpretation of the four word lists.** “With” and “Without” show the positive weights of the separate and absent fits. “Stronger” and “Weaker” give the signed adjustments from *one interaction model*. They are neither a subtraction of independently fitted coefficients nor a test of their significance. A positive adjustment could make a negative slope less negative. The exported `interaction` list reports effective slopes, `change` positive adjustments and `decrease` negative adjustments. Up to 30 per list are saved. The site displays 12.

## Trace Marx in the 1970s {#marx}

| Role before thinning | A both | B Marx only | C democracy only | D neither |
|---|---:|---:|---:|---:|
| Training | 1,687 | 19,981 | 54,635 | 2,356,278 |
| Calibration | 680 | 5,842 | 18,876 | 772,868 |
| Test | 613 | 7,384 | 18,783 | 778,725 |

- Each training arm ends up with 1,687 positives and 5,061 negatives. Calibration ranks 6,522 Marx pages. Test ranks 7,997 pages from 904 records, with 613 positive pages from 226 records. `train_records` in the scores counts the context-present training arm, repeated across methods.
- In [conditional.csv](../data/corrected_20261222/conditional.csv), AP is .26328 absent, .30974 shared, .31319 interaction and .29975 separate. Separate minus shared is −.00999, about 1 AP percentage point. Interval −.02595 to +.00370. Interaction minus shared is +.00345 with interval −.00037 to +.00752.
- In [masked.csv](../data/corrected_20261222/masked.csv), the vocabulary falls from 9,999 to 9,994 columns. Separate AP .28002, shared .29131, difference −.01129. The strongest positive [masked adjustments](../data/corrected_20261222/masked_words.csv) are *experience* (+.14459) and *Schumpeter* (+.13981) in log-odds units. *Dictatorship* is sixth (+.11704). They do not quantify the change in AP.

## Across cases and masks

| Model | Exact AP | Mean change from shared | Family-masked AP | Mean change from shared |
|---|---:|---:|---:|---:|
| Shared | .42376 | — | .40260 | — |
| Separate | .42589 | +.00213 | .40461 | +.00200 |
| Interaction | .42943 | +.00567 | .40857 | +.00597 |
| Absent | .33427 | −.08950 | .30730 | −.09530 |

- Give each supported term–decade one vote. Marx has five, other terms six. Separate wins over shared in 27/59 with exact removal and 23/59 with family removal. Interactions win 49/59 and 48/59. Count wins separately from effect sizes. Separate training can hurt, for example Aristotle in the 1860s.
- For each case, sample the test bibliographic keys with replacement 250 times. All pages from a key share its bootstrap multiplicity and all four models share those draws. Recalculate AP including score ties. Subtract shared AP **within** each resample. `lo` and `hi` are the 2.5th and 97.5th percentiles of that difference. There is no retraining. Of the 59 exact separate-model intervals, 6 are wholly positive and 17 wholly negative.
- Variability from estimation, term selection, partition choice and multiple comparisons is outside these intervals. Cases share pages and records. The two sets of intervals do not test the difference *between* masks. High AP for a name may reflect bibliographies or repeated titles. Compare within the same case, not directly to the four-reader scores.

# Questions from the earlier draft {#draft}

Use the line references as search hints in [The Vector Space of Democracy](../Paper/The_Vector_Space_of_Democracy.qmd). No text, inline calculation or figure in that document was updated here.

| Draft landmark | What needs checking against the current analysis |
|---|---|
| Around 57–61, four interpretations and the page | The page remains the observation. Record separation is now explicit. The trees supply unsigned importance. |
| Around 195, imbalance and balanced samples | V4 uses within-volume training subsampling, generally up to 3 negatives per positive. Held-out class proportions are observed. The old sample-size calculations read different objects. |
| Around 225, Bayes package and posterior | Cite the implementation actually used. V4 computes smoothed log-count distributions directly, distinguishes scoring from word display and uses a fitted probability correction. |
| Around 255, Marxist authors and fiction | Those corpus restrictions belong to a different experiment. A Marx token on a page does not classify its volume or author as Marxist. |
| Around 270, defaults, ten folds, PPMI trees, decline after 1830 | Replace the underlying evidence before drawing on those claims. V4 has calibration-based selection, count trees, AP and a change in training cap at 1830. A trend in predictive performance is not a direct measure of variety. |
| Around 332–334 and downstream plots | Earlier normalization and model averaging need a specific justification. The v4 display retains only top lists and uses different importance definitions. Keep each reader’s results identifiable. |

## Variety, turnover and clusters are different measurements

- **Concentration within a period.** [coefficient_entropy()](../R/coefficient_stability.R) computes Shannon entropy in bits, `−sum(p log2 p)` over a full normalized positive weight distribution. `2^H` is the effective number of equally weighted words. Look in [v2 metrics](../data/v2_20261220/metrics.csv) for `entropy_bits`, specifying engine, primary cap and mask. More evenly spread weights can reflect weaker regularization or larger vocabularies. This does not count historical senses.
- **Turnover across periods.** Jensen–Shannon divergence equals entropy of the mean distribution minus mean entropy. Align the full union of spellings including zeros. [V2 adjacent comparisons](../data/v2_20261220/adjacent.csv) matched caps and averaged 25 cross-decade draw pairs. For the 16 transitions from 1850s→1860s onward with [disjoint controls](../v2/control.R), exact-removal mean between-decade divergence was .583 bits versus .544 within, using the [longer penalty search](../data/corrected_20261222/v2/adjacent.csv). The within reference averages the two endpoints, each with five disjoint pairs. A vocabulary can turn over completely with unchanged entropy.
- **Coexisting patterns among volumes.** [Confirmation](../confirm/groups.R) contrasted positive and comparison page vocabulary within volumes, filtered the democracy family, combined spellings, applied inverse volume frequency and normalization, then used 25 singular vectors and per-decade k-means (3–7 groups). [Stability analysis](../confirm/cluster.R) repeated fits on 12 subsamples of 80%, compared assignments to held-out volumes and measured adjusted Rand agreement. At five groups with publication terms filtered, the median across decades was .432. [1860s profiles](../data/confirm_20261220/groups.csv) distinguish classical and electoral vocabulary. Mixed volumes and unstable boundaries limit claims about discrete senses.
- **Family sensitivity.** In [v2](../DEMOCRACY_V2.md) with alpha .5, the 19-period elastic-net mean AP fell from about .261 to .234 after masking `democra*`. That result supports prediction from vocabulary beyond the obvious relatives. V4’s main four-reader site uses exact removal only. The family toggle belongs to the conditional tab. V2 filters before the vocabulary cap, v4 conditional after it.

**Still open for the paper.** To examine whether later usage is more varied, compare periods at matched information levels, repeat within BK and SE and comparable places or genres, and check sensitivity to rare spellings, bibliographies, weight sparsity and overlapping editions. Use full per-draw weights for entropy and divergence. The site’s truncated lists cannot recover them. Check page examples where access permits before assigning historical labels to clusters. These are proposed checks.

# File map and reproducibility {#files}

## Which parts use targets?

| Stage | Where to look | How it runs |
|---|---|---|
| Earlier production graph and manuscript | [_targets.R](../_targets.R), [object_parameters.R](../object_parameters.R), [config](../config/README.md), [HPC runbook](../HPC.md) | Configured targets graph with local or Slurm workers. The old manuscript and Appendix read earlier products. A default run will not recreate the current site. |
| V2 design | [local.R](../v2/local.R), [prepare.R](../v2/prepare.R), [design.R](../v2/design.R) | Separate local targets store for archived inputs and TSVs. |
| V2 extraction, fits, reporting | [Slurm wrapper](../slurm/v2.sh), [pipeline.R](../v2/pipeline.R), [publish.R](../v2/publish.R) | Python stages files. `TARGET_RUN=democracy_v2` switches the project entry point to an opt-in graph for fits and controls with isolated stores. A separate local graph publishes v2. [Runbook](../v2/README.md). |
| V3 tuning and feasibility | [scripts](../v3/README.md), [census.R](../v3/census.R), [report.R](../v3/report.R) | Standalone scripts on frozen v2 inputs. |
| V4 four readers | [schedule.R](../v4/schedule.R), [job.sh](../v4/job.sh), [run.R](../v4/run.R), [resources](../cluster_resources.R) | Standalone Slurm arrays. Prepare by decade, then paired tree and linear fits. `frozen` links to v2, `prior` to v3, `lib-candidate` to the isolated LiblineaR installation. |
| V4 conditional | [design.R](../v4/design.R), [context.py](../v4/context.py), [conditional.R](../v4/conditional.R) | Separate extraction, packing, exact fit and masked fit stages. `V4_MASK=1` selects the second pass. |
| V4 tables, accounts and site | [report.R](../v4/report.R), [accounting.R](../v4/accounting.R), [view.R](../v4/view.R) | Ordinary local scripts. No live HTRC access or targets store needed for the site. [Runbook](../v4/README.md). |

**If moved into targets later.** Start at the boundary between saved fits and published tables. Declare input files and the template, CSS and JavaScript as dependencies. Add checks before producing HTML. Next, branch by target term and decade with shared extraction and per-draw models. Branch separately for context and mask. Keep private files outside the publication tree and avoid simultaneous writers in one store. Let one scheduler own each fit. Preserve the archived v4 data as regression checks. This is a possible design only.

## Following an output back to its inputs

- V4 private archives live under `exports/v4-20261221`. For a main reader, compute the zero-based file index `5 * ((year - 1700) / 10) + draw - 1`. For 1940 draw 1, look in `results/linear-120.rds` or `results/tree-120.rds`. The former contains metrics, three sets of map weights, Bayes log ratios and input counts. The latter holds metrics, gain and validation history. They are summaries, insufficient to reconstruct arbitrary page predictions or retrain without the inputs.
- Conditional files are `results/context-YEAR-TERM.rds` and `results/masked-YEAR-TERM.rds`. Use [design.csv](../data/v4_20261221/design.csv) for candidate counts and [conditional.csv](../data/corrected_20261222/conditional.csv) or [masked.csv](../data/corrected_20261222/masked.csv) for realized arm sizes and AP. Use [context_words.csv](../data/corrected_20261222/context_words.csv) or [masked_words.csv](../data/corrected_20261222/masked_words.csv) for signed coefficients. The longer-search fits behind these tables are in `exports/penalty-20261222/results`.
- The [decade ledger](decades.csv) joins the frame, volume assignments, [coverage](../data/v2_20261220/coverage.csv), primary v2 inputs and v4 scores, with the elastic net from the longer search. `frame_keys_in_decade` counts keys before assignment. Some occur in multiple decades, so do not sum that column for a global count. `train_union_*` deduplicates across draws. `*_min` and `*_max` are per-decade extrema across draws. `test_prevalence` is a fraction. `ap_*` are five-draw means.
- [audit.R](audit.R) regenerates both notebook CSVs from the private archived metadata and lists plus public aggregates. Run `Rscript --vanilla notes/audit.R` from the project root with the archived inputs present. It checks the recorded splits, roles, count consistency and score summaries. It does not re-extract pages or refit models. The author’s notebook is a dated snapshot. Review embedded numbers if inputs change.
- For reproducibility, preserve the private membership files, context split, raw and eligible lists, EF release information, image, package versions, scripts, result files and checksums. Rāpoi scratch is temporary. The [v2 environment record](../v2/README.md) reports glmnet 4.1-10 and yardstick 1.3.2. V4 explicitly checks XGBoost 3.1.2.1 and LiblineaR 2.50-2. Main fit seed `100 * year + draw + 731`. Use the archived environment when exact floating-point replication matters.
- [V4 Slurm accounting](../data/v4_20261221/accounting.csv) covers 381 array elements including the conditional work, 23.82 CPU-hours used of 27.97 allocated (85.2%). Sum CPU time and divide by summed elapsed time × allocated CPUs, excluding job steps. Preparation 53.3%, tree fitting 88.3%. Two workers per job, single-thread math libraries. Earlier experiments, building the original matrices and the ongoing workset collection are outside this denominator. It gives no memory guarantee for older DFM workers.

## Small checks in R

These use CSVs alone. Run from the project root. The conditional change summary gives each supported case equal weight.

```r
folder <- "data/corrected_20261222"
get_csv <- function(name) read.csv(file.path(folder, paste0(name, ".csv")),
                                    fileEncoding = "UTF-8", na.strings = "")
p <- subset(get_csv("performance"), target == "democracy")
aggregate(cbind(ap, f1, roc, loss) ~ tag, subset(p, cap == 3000), mean)
sum(unique(p[c("year", "hits")])$hits)
s <- subset(get_csv("scores"), target == "democracy")
subset(s, year == 1940 & draw == 1)
r <- subset(get_csv("rankings"), target == "democracy")
subset(r, year == 1940 & tag == "elastic" & pos == "all" & word == "liberty")
x <- subset(get_csv("conditional"), method == "separate")
c(cases = nrow(x), wins = sum(x$delta > 0), above = sum(x$lo > 0),
  mean_difference = mean(x$delta))
```

# Editing the website {#website}

The [current page](../data/v4_20261221/index.html) is one offline HTML file. It embeds six tables’ worth of aggregate data, CSS and JavaScript. The generated file is covered by the repository’s HTML ignore rule. Keep edits in the source files so a rebuild preserves them.

| I want to change… | Edit here | Watch for |
|---|---|---|
| Heading, explanatory copy, tabs, labels, Methods | [page.html.in](../v4/page.html.in) | Keep element IDs and the three standalone placeholder lines. Some text changes when the tab or reader changes. |
| Colours, typography, spacing, mobile width | [site.css](../v4/site.css) | CSS variables at top. Reader colours also appear in `palette` in JS. Both desktop and mobile use a 32-column grid. |
| Initial selections | [site.js](../v4/site.js), near the top | `options` selects 1940 and elastic, 1970 and Marx. `pins` starts with liberty and freedom, `limit` with 18 additional rows. The template controls first metric, POS, row mode, colour and mask. |
| Performance plot | `chart()` in site.js | Draws an SVG, one point per decade mean. Fixed coordinates assume 32 periods and shade 13. The year buttons move by ten. The displayed sample uses `test_n` and the selected cap. |
| Word lists, search, shading and download | `lookup()`, `buildIndex()`, `heat()` and `download.onclick` in site.js | Search covers the union of retained lists for that reader and POS. Share colours use square-root scaling relative to the largest displayed share. Changing visible rows can change the colour scale. The download covers visible rows and pinned words across all years. |
| Historical peaks | `buildIndex()` and `heat()` | Start with recurrent words, select a subset, then order those by peak mean share. Earliest wins equal peaks. This is not a search for the biggest change. |
| Conditional tables and labels | `contexts()` and `conditions` in site.js | Looks up scores by term, period, mask and method. The insufficient-data message currently assumes 1860s Marx. |
| What the browser receives | [view.R](../v4/view.R) | It builds a JSON payload and substitutes `__DATA__`, `__STYLE__`, `__SCRIPT__`. Changing a column here often needs a matching JS edit. |
| How scores or lists are aggregated | [report.R](../v4/report.R) | `read_main` validates inputs, `ranked` sets the 50-word rule, `publish_models` aggregates and `publish_context` exports conditional results. These changes need the private saved outputs. |

**Data structure.** `db.models` is [performance.csv](../data/v4_20261221/performance.csv). `db.words["1940 elastic all"]` packs [support.csv](../data/v4_20261221/support.csv) into parallel arrays of spellings, draws, median ranks and shares. `db.context` joins the two conditional score tables with `mask` equal to `exact` or `family`. `db.terms["family 1970 marx change"]` holds parallel spelling and weight arrays. The raw page data, book lists, per-draw scores and full feature weights are outside the HTML.

**Smallest edit cycle**, from the project root in PowerShell with project R packages and Node available. Only the first command rewrites the site.

```powershell
Rscript v4/view.R
Rscript v4/check.R
node v4/check.js
```

Open the regenerated file locally. Try `#view-atlas`, `#view-contexts` and `#view-notes`. Check narrow screens, pinned words, keyboard focus, the 1940s example, the missing Marx case and the CSV download. [check.R](../v4/check.R) checks tables and packaging. [check.js](../v4/check.js) exercises the distributed script with a simulated document. Neither inspects browser layout. If changing aggregation, run `Rscript v4/report.R main context masked` **before** rebuilding. There is no reason to run the full manuscript or submit jobs for a design edit.

# Expanding to related words {#expansion}

The first design below is now implemented for liberty and freedom. See [the new study](../DEMOCRACY_V5.md) for the verified exports and sample overlaps. The planning notes and 13-term checkpoint below describe the earlier state of the project.

**Yes.** The same four-reader design can be used for other outcomes. The website currently has a single target, *democracy*. Typing *liberty* into “Follow a word” looks up its importance for predicting democracy. Selecting it as a condition restricts the test pages. Neither operation trains a classifier to predict liberty.

## Evidence from the incoming worksets

The [collection plan](../worksets/README.md) covers *democracy, democratic, liberty, freedom, equality, suffrage, representation, republic, republican, aristocracy, monarchy, dictatorship* and *tyranny*. Thirteen queries × 32 decades = 416 slices. [collect.py](../worksets/collect.py) retrieves Solr exports and checks the terminal response. [catalog.py](../worksets/catalog.py) implements the catalogue rule. [sync.py](../worksets/sync.py) stages missing EF files. [read_ef_workset()](../R/workset_functions.R) reads a frozen slice with `eligible = TRUE` for filtered membership.

The **20 December 2026 local checkpoint** records 89 processed slices, including all 13 in the 1700s, 1790s and 1830s. It is an earlier snapshot of job 3899497. Live Rāpoi status could not be verified when preparing these notes. An eligible list alone does not certify EF coverage. Check `.\slurm\worksets-status.ps1`, the final cache audit and any missing or unavailable IDs before declaring completeness. For an early pilot verify every required slice and selected EF path independently.

[1830s overlap audit](worksets-1830.csv) from the local eligible lists, using HTIDs. The union across all 13 terms has 53,032 volumes. Presence in two worksets can reflect different pages.

| Target | Eligible volumes | Also in democracy | Outside democracy |
|---|---:|---:|---:|
| democracy | 10,501 | 10,501 | 0 |
| democratic | 9,484 | 6,391 | 3,093 |
| liberty | 48,383 | 10,353 | 38,030 |
| freedom | 42,932 | 10,110 | 32,822 |
| equality | 26,633 | 8,599 | 18,034 |
| suffrage | 11,239 | 5,601 | 5,638 |

## Two research designs

1. **Each word in its own workset.** Closest replication of the current study. Which vocabulary predicts *liberty* in volumes retrieved for *liberty*? Use the same record separation, cap rules, sampling, four recipes and calibration procedure. This includes uses beyond democracy books. Differences across targets also include differences in the sampled collections and outcome prevalence.
2. **Several words in a shared collection.** For direct comparison, deduplicate the union of chosen worksets, assign records once and evaluate every outcome on the same held-out pages. Publish the selection rule and each base rate. A common union is still conditioned on one or more search hits. To keep genuinely identical rows, set page eligibility once, define how empty pages are scored and keep all outcomes hidden in a common-predictor sensitivity analysis. Target-specific negative sampling will otherwise change the training pages even with identical volume assignments.

**Suggested pilot.** Start with *liberty* and *freedom* in the 1830s alongside democracy. Both are existing map examples and have large, verified local lists. Add the 1940s and 1990s after checking coverage. Keep one separate democracy benchmark that reproduces v4 unchanged. For a common sample, refit democracy alongside the new targets. Label it as a new comparison.

## Changes needed before fitting

- **Define each outcome explicitly.** Store the retrieval token, accepted spelling(s), POS tags, exact exclusion, optional family exclusion and display name. A noun rule for *liberty* is a plausible start. An adjective rule for *democratic* requires a separate POS decision. *Republican* can be a party name, noun or adjective. Preview tagged counts and check hand-picked examples. A broad stem can remove historically interesting neighbours. Preserve an exact-only baseline.
- **Parameterize the code.** Replace assumptions about democracy in [extraction](../pilot/extract.py), [vocabulary filtering](../R/pilot_validation.R), [fit preparation](../v4/run.R), [ranking](../v4/report.R) and checks. Existing matrices omit democracy and subsample negatives according to the democracy label. They cannot recover the needed pages for another target. Re-read the cached EF, ideally once per selected volume for all labels. Assess conditional studies separately and exclude target–condition identities.
- **Protect comparisons.** Keep the original artifacts read-only. Version by target, sample design, label and mask. Audit the number of keys, selected and contributing volumes, positive pages and positive records by role. Keep a reason for each unsupported case. Lock model settings for a first replication, recalibrate per target and draw, and label any later retuning separately. Benchmark CPU and memory on a few shards before scaling. Twelve additional full grids would imply up to 7,680 additional reader evaluations before conditional work.
- **Extend the browser.** Add distinct selectors for “Predict” and “Page mentions”. Include target and sample design in data keys, cache invalidation and CSV filenames. Derive period selection, sample shading, grid width, valid contexts and empty messages from actual data. Do not draw a line through a missing result or equate it with zero. Separate offline pages per outcome with a shared index would preserve portability if a combined payload gets large.
- **Acceptance checks.** Reproduce the frozen democracy counts, AP and ranks. Test a missing period, an unsupported context, a sparse adjective target and a word with more than one POS. Verify no exact target survives as a predictor, no record crosses roles, all readers see the same test pages within a case, and no IDs or private paths enter the site.

The shared-sample alternative remains a proposal. The expanded study runs outside the production pipeline. It leaves the manuscript and its generated figures alone.
