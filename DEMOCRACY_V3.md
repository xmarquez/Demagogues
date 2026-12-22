# Democracy in context, studies 3A and 3B

Rāpoi, 20–21 December 2026 · [Open the offline explorer](data/v3_20261220/explorer.html) · [Reproduce the studies](v3/README.md)

## Which words should we condition on?

**Start with Marx, Aristotle and Tocqueville, alongside liberty, freedom, equality and class.** The thinkers offer distinct historical points of reference. The concepts give us frequent contexts and a way to follow the changing prominence of liberty and freedom found in [v2](DEMOCRACY_V2.md). For a comparison of names with intellectual traditions, add *Marxism*, *socialism* and *communism*. An occurrence of *Marx* by itself establishes neither a reference to Karl Marx nor the author's political commitments.

### How much material is there?

We read 23,775,973 eligible English body pages in 77,708 volumes from 74,684 bibliographic records in six samples from the frozen democracy workset. Of those pages, 518,473 carried the noun *democracy*. We included all the eligible negative pages for this census. The classifiers' sampled training negatives would substantially undercount opportunities to discuss a context without mentioning democracy.

The table counts **distinct bibliographic records with at least one page containing both words** in the union of the five training draws. A record counts once even if it contributes multiple volumes. The training pool differs in size by decade. Use these numbers to plan an experiment, not to infer a time trend in prevalence.

| Context | 1860s | 1900s | 1920s | 1940s | 1970s | 1990s |
|---|---:|---:|---:|---:|---:|---:|
| Marx | 2 | 257 | 404 | 776 | 1,132 | 1,042 |
| Marxism | 1 | 19 | 114 | 445 | 814 | 896 |
| Socialism | 110 | 1,157 | 1,341 | 1,886 | 2,428 | 2,208 |
| Communism | 39 | 290 | 556 | 1,944 | 1,969 | 2,064 |
| Aristotle | 224 | 493 | 444 | 519 | 438 | 485 |
| Tocqueville | 543 | 549 | 278 | 321 | 688 | 701 |
| Liberty | 2,329 | 3,206 | 3,427 | 3,746 | 2,695 | 2,410 |
| Freedom | 1,817 | 2,614 | 3,663 | 5,346 | 5,111 | 5,265 |
| Equality | 1,056 | 1,802 | 2,241 | 2,582 | 2,797 | 2,856 |
| Class | 1,347 | 2,899 | 3,559 | 3,886 | 4,219 | 4,088 |

[All 30 terms](v3/terms.csv) · [Results for 180 combinations](data/v3_20261220/feasibility.csv) · [Counts by sample and split](data/v3_20261220/cells.csv)

### The Marx example

In the 1970s training pool, 2,980 pages mentioned both words, 33,207 mentioned Marx alone, 92,294 mentioned democracy alone and 3,907,871 mentioned neither. **1,001 volumes** had both a Marx page with democracy and a Marx page without it. That gives us a useful within-volume comparison. The largest bibliographic record contributed 1.9% of joint pages.

The 1900s have 551 joint pages in the training pool, but only five in the calibration books and ten in the test books. The latter ten come from three records. Reserving more books for assessment would help more than expanding the training pool.

### What counts as feasible?

For each of the four cells we required at least 100 pages from 50 bibliographic records in training and at least 20 pages from ten records in each of calibration and assessment. These are exploratory planning thresholds, not a power calculation. We counted case-insensitive exact tokens in the body, with any part of speech for the condition. Democracy required NN, NNP or NNS. Eligible pages have at least three sentences and an English page language code. A book can contribute pages to several cells.

- **Keep the existing v2 splits.** 100 of 180 term–decade combinations passed for all five training draws and both assessment sets. Nine terms passed in every decade. They were *church, class, education, equality, freedom, liberty, party, republic* and *women*. Marx passed only in the 1970s.
- **Redesign the splits for conditional prediction.** We tried 100 random 60/20/20 partitions by bibliographic record within the pooled v2 training books. We kept all volumes of a record together, used the same assignments for all terms and left the v2 assessment sets and the 3A reserve outside the experiment. In 165 of 180 combinations all 100 partitions passed. Twenty terms passed every time in all six decades, including Aristotle, Plato and Tocqueville. Marx passed every time from the 1900s onward. Marxism passed 94 times in the 1920s and every time from the 1940s.
- **Check the meanings of rare hits.** The 1860s include four joint pages for *Lenin* from one record and one for *fascism*. Inspect dates, reprints, serial records, OCR and ambiguous names before interpreting such hits. The same caution applies to frequent terms such as *class* and *party*.

A useful next comparison is to train on context pages, excluding both the condition and target from the predictors. Compare the resulting model with a general model on the same unseen context pages. Match record and page counts, compare within books where possible, and measure the extra predictive value of interactions. A second pass could exclude both word families to reduce dependence on forms like *Marxist* or *democratic*. No conditional model was fitted in this feasibility study.

## Which classifier should we use?

**Keep elastic net for signed word associations and use XGBoost as a second predictive benchmark.** Both improved. XGBoost led on average precision (AP) overall, helped by an unusually large advantage in the 1860s. Across the five other decades tuned elastic net averaged .2785 and tuned XGBoost .2741. This sensitivity check was prompted by the results. The data give little reason to choose a single reader for every decade.

| Model | Baseline AP | Selected AP | Selected F1 | Selected ROC AUC |
|---|---:|---:|---:|---:|
| XGBoost | .2623 | .2827 | .3313 | .8951 |
| Elastic net | .2760 | .2794 | .3298 | .8989 |
| LiblineaR L2 SVM | — | .2607 | .3177 | .8882 |
| LiblineaR L1 SVM | — | .2499 | .3102 | .8947 |
| Multinomial / complement naïve Bayes | .1765 | .1893 | .2589 | .8517 |

The comparison uses **1,200 fresh volumes**, 200 per decade, excluding bibliographic keys used in the pilot, confirmation and v2 studies. Different records may still be related editions. Of 404,476 scorable evaluation pages, 8,418 contained the target noun. All models remove the exact word *democracy* and retain related words. Models share training draws of up to 3,000 volumes, 120 calibration books and the same new assessment books per decade. Draws overlap. Each decade carries equal weight and draw-level comparisons are descriptive.

| Decade | XGBoost | Elastic net | L2 SVM | L1 SVM | Bayes |
|---|---:|---:|---:|---:|---:|
| 1860s | .326 | .284 | .280 | .213 | .255 |
| 1900s | .225 | .226 | .210 | .202 | .138 |
| 1920s | .211 | .209 | .192 | .190 | .145 |
| 1940s | .363 | .373 | .353 | .363 | .273 |
| 1970s | .208 | .225 | .199 | .197 | .135 |
| 1990s | .363 | .360 | .330 | .334 | .191 |

### What tuning changed

1. **XGBoost.** Raising the ceiling from 180 to 600 and patience from 15 to 35 improved mean AP to .2768, accounting for most of the gain. A separate 30-setting screen selected depth 7, learning rate .025, row sampling .8, feature sampling .3, L2 penalty .5 and minimum child weight 1. At full size this beat the baseline in 29 of 30 paired draws. Four selected the maximum of 600 rounds. The baseline reconstructs the old stopping rule on the longer training path. It uses the same new test books as the other models.
2. **Elastic net.** Alpha .1 won on calibration AP over .5 and .9 in all 30 draws. The improvement over the .5 baseline held in all 30 paired evaluations. This is the edge of the grid, leaving room to examine stronger ridge weighting in a future study. Denser weights can affect historical entropy comparisons. The first search tried 35 penalties and chose the weakest in all 30 draws at every alpha. The elastic-net results here come from a [longer search](penalty/README.md) that adds 30 weaker ones.
3. **LiblineaR.** Version 2.50-2 completed both SVMs in every decade. The 80-setting screen selected length-normalised PPMI at cost .1 for both, with class balancing for L1 only. Continuous margins were checked against the solver's class predictions.
4. **Naïve Bayes.** Among 144 configurations per draw, calibration chose binary counts 16 times and logarithmically weighted counts 14 times. Smoothing of .1 or less won 28 times. Tuning improved all 30 paired evaluations. The private checkpoints retain the log weights and class-conditional probability differences for historical comparisons.

[Evaluation scores](data/v3_20261220/metrics.csv) · [Decade means](data/v3_20261220/by_decade.csv) · [Overall means](data/v3_20261220/performance.csv) · [Elastic net with the longer search](data/penalty_20261222/fits.csv). The first three files and the offline explorer hold the original search.

## Run quality

All 270 planned evaluations finished. The six preparation jobs initially reported a failure after saving their data, because the wrapper expected a nonempty return. The code now returns the saved path. All 36 input files were read successfully. All 30 full training and calibration counts and the elastic-net penalty choices in the original search agreed with v2. Eight logistic calibration warnings flagged near-zero or near-one fitted probabilities. All corrections converged with finite losses. AP uses the original ranking.

[Slurm accounting](data/v3_20261220/accounting.csv) recorded **10.72 of 19.20 allocated CPU-hours used (55.8%)** including preparation, peaking at 200 CPUs across these arrays. The full tree paths used about one CPU of two. The paired tree screen achieved 92.4% and the linear jobs 81.2%. The census averaged 52.1%, with 21.8% on one node and about 79–81% on the others. The cause of that discrepancy remains open. Future submission scripts pair full tree paths and reduce concurrency. That revision passed syntax checks and has yet to be benchmarked.

The offline explorer and aggregate tables contain no book identifiers. No changes were made to the manuscript, default production graph or public website.
