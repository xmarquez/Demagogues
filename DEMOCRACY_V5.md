# Predicting democracy, liberty and freedom

[Open the interactive study](docs/index.html) · [Code, data dictionary and reproduction](v5/README.md) · [Author’s notebook](notes/README.md) · [Original democracy report](DEMOCRACY_V4.md)

## What changed

- **Target.** Choose *democracy*, *liberty* or *freedom*. Each label means the lowercase spelling occurs as a noun (NN, NNP or NNS) in the page body. All tags of the target spelling are hidden. In a liberty fit, *freedom*, *liberties* and *democracy* are valid predictors. No family mask is applied to these comparisons. A later [refit with related words hidden](families/README.md) supports the change in *liberty* and *freedom* reported below.
- **Sampling.** Each target starts from its own Solr search. The same four readers share five training draws and fixed calibration and test volumes within a target and decade. The draws can overlap. A target’s test books stay separate from its training and calibration books across decades. Different targets can share volumes in different roles.
- **Tuning.** Transfer the four v4 recipes, including the SVM cost and Bayes smoothing. Choose the elastic-net penalty and XGBoost stopping round anew for each draw on calibration books. The elastic-net results come from a [longer penalty search](penalty/README.md) run on 22 December, because the first one usually chose the weakest of its 35 penalties. Use the same calibration procedure for probability and F1 thresholds. The v3 tuning study concerned democracy. The new outcomes have no separate hyperparameter search.
- **Continuity.** Democracy scores and rankings for the SVM, naïve Bayes and XGBoost come from the frozen v4 tables. The older [standalone page](data/v5_20261221/index.html) shows the original elastic-net search for all three words. The conditional experiment remains democracy only. Neither the manuscript nor the production targets store is an input to this build.

## Results to check first

All three targets cover 32 decades from 1700–1709 to 2010–2019. The main tables contain 1,920 evaluations (3 targets × 32 decades × 5 draws × 4 readers), including 640 for democracy. The 472 conditional evaluations are separate.

**How often do the words predict one another?** In the [all-POS rankings](data/corrected_20261222/crosswords.csv), one decade has 20 lists per target, from four readers and five draws each. Count appearances among the leading 50 spellings. The intervals below describe patterns noticed after looking at the results. They are exploratory.

| Predictor → target | 1830s–1890s, out of 140 | 1990s–2010s, out of 60 |
|---|---:|---:|
| Liberty → democracy | 121 | 8 |
| Freedom → democracy | 55 | 60 |
| Democracy → liberty | 2 | 51 |
| Democracy → freedom | 0 | 60 |
| Liberty → freedom | 140 | 60 |
| Freedom → liberty | 140 | 60 |

- The additional fits reveal the reverse direction. In the last three decades, *democracy* still makes 51 of 60 liberty lists even though *liberty* makes only eight democracy lists. For freedom the relationship runs both ways in every late list.
- *Freedom* appears in every democracy list from the 1910s onward, except one in the 1920s. Both *liberty* and *freedom* appear in at least 19 of the 20 democracy lists each decade from the 1910s through the 1940s. A gradual change in the mix is more plausible to investigate than a single handover date.
- Liberty and freedom appear in one another’s lists in all 380 fits per direction from the 1830s through the 2010s. To distinguish the strength of these associations, inspect rank and share within one reader. Top-50 recurrence alone has reached its ceiling.
- The lists share data across readers and draws. Do not treat them as independent trials. The patterns could reflect changes in vocabulary, genres, publication coverage or the other predictors competing for a place in the top 50. They do not establish a change of meaning on their own.

**How well do the readers rank pages?** [Mean average precision](data/corrected_20261222/common.csv) over the 19 decades from the 1830s through the 2010s, with 3,000 selected training volumes per draw for every target. Take means within decade, then weight decades equally. The prevalence column is also an equal-decade mean.

| Target | Positive rate | Elastic net | Linear SVM | Naïve Bayes | XGBoost |
|---|---:|---:|---:|---:|---:|
| Democracy | 2.03% | .2642 | .2584 | .1598 | .2700 |
| Liberty | 2.87% | .2043 | .1908 | .1619 | .2024 |
| Freedom | 2.84% | .2001 | .1924 | .1624 | .1976 |

XGBoost leads on average precision in 10 of 19 democracy decades. Elastic net leads in ten liberty decades and eleven freedom decades. Its mean advantage over XGBoost is below .003 on each new target. Treat these as near ties without a paired uncertainty analysis. Elastic net has the highest mean ROC AUC on all three.

**All-period sample counts.** Count each target–decade test set once. The original democracy study has 4,821 contributing test volumes, with 26,108 positives among 1,657,275 pages. Liberty has 6,238 volumes and 71,947 positives among 1,913,688 pages. Freedom has 6,043 volumes and 46,140 positives among 1,856,653 pages. The full 3,000-volume training cap applies in 19, 23 and 22 decades respectively. In the common 19 decades, actual contributing volumes per draw range from 2,949 to 2,999 for liberty and 2,973 to 3,000 for freedom.

## Worked example for checking the 1830s

Use the [coverage](data/v5_20261221/coverage.csv), [draws](data/v5_20261221/samples.csv), [holdout results](data/corrected_20261222/performance.csv) and [overlap](data/v5_20261221/overlap.csv) tables. The units change at each step.

| Stage | Liberty | Freedom |
|---|---:|---:|
| Distinct Solr volume IDs | 57,565 | 50,518 |
| Catalogue-eligible volumes with bibliographic keys | 48,383 | 42,932 |
| Distinct keys before previous reservations | 22,882 | 19,676 |
| Available keys | 22,830 | 19,477 |
| Union of training volumes across five draws | 12,251 | 11,850 |
| Volumes contributing pages in draw 1 (3,000 selected) | 2,997 | 2,997 |
| Positive / total training pages in draw 1 | 40,909 / 160,852 | 27,250 / 107,349 |
| Positive / total calibration pages from 120 selected volumes | 2,180 / 37,630 | 1,114 / 36,862 |
| Positive / total test pages from 200 volumes | 3,433 / 65,016 | 1,654 / 63,240 |
| Test positive rate | 5.28% | 2.62% |
| Mean XGBoost average precision | .3112 | .2326 |

- Across all roles the selections have 4,319 volume IDs in common. Just one is in both test sets. Within a row of the site’s comparison table, compare readers on the same pages. Across rows, both prevalence and book selection change.
- In the all-POS elastic-net view, *freedom* has median rank 1 for liberty and *liberty* has median rank 1 for freedom. Both appear in all five draws. Other recurrent words include *take* and *set* for liberty, *restraint* and *independence* for freedom, and *aristocracy* and *monarchy* for democracy. Counts retain no word order. A phrase such as “take the liberty” is a hypothesis that requires separate evidence of adjacency.
- Under **Compare the three worksets**, read the six rows from predictor to target. The number is the count of appearances in five top-50 lists. An unlisted word may still have nonzero weight. The three linear readers use positive associations. XGBoost uses gain, which has no sign.

## Collection and replication

Rāpoi’s earlier 13-word collection stopped before completing all searches. For these two nouns, 39 complete archived slices were reused, three were recovered on Rāpoi and 22 were recovered locally. The failed liberty export for 2000–2009 was replaced by two verified five-year responses with disjoint IDs. All searches use the same Solr core and count aggregation. The 2023 catalogue filters English volumes and publication dates before drawing samples. The order in which available groups were frozen matters for bibliographic keys represented in more than one period. Use the archived selections to reproduce these results.

The new run uses rsync only for missing **selected** volumes. An eligible volume list does not imply every file in that list is mirrored. The raw lists, eligible lists, book assignments and model outputs are in the private archives. The website contains aggregate data only. See [the runbook](v5/README.md) for file names and the cluster procedure.

- Across training unions, calibration and test roles, the new targets selected 311,353 liberty volumes and 310,685 freedom volumes. They share 62,836 IDs, leaving 559,202 distinct volumes. Only 190 volumes belong to both test sets. These counts exclude the original democracy sample.
- Of the distinct volumes, 148,730 required transfer (24.34 GB). Two overlapping transfers lost entries from a shared bookkeeping file. The per-volume integrity checks were separate. The [reconstructed ledger](v5/README.md#transfer-audit-for-the-december-run) agrees with every group count and all 127,654 intact entries. The remaining 21,076 have newly computed hashes. Future groups write separate logs.
- [Slurm accounting](data/v5_20261221/accounting.csv) covers the two new targets, including archive jobs, the transfer audit and the cancelled network collector. It excludes earlier workset collection and all local work. Recorded CPU time was 75.50 of 97.63 allocated core-hours (77.3%). The two fit stages together reached 82.2%, with 83.1% for XGBoost. The peak was 204 allocated CPUs. All 1,074 extraction, packing, preparation and fit tasks completed.
- Matrix preparation used 46.2% of its allocation, but accounted for only 2.10 core-hours. The highest sampled batch RSS was 9.89 GiB during preparation. Sampling can miss short peaks. The 80 GB failures seen with earlier workers did not recur in these tasks. For another run, keep transfers bounded and benchmark paired preparation on the larger decades before changing memory limits.
