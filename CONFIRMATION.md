# Predicting democracy in a fresh set of books

20 December 2026 · HathiTrust Extracted Features · [Study design](confirm/protocol.md) · [Reproduction guide](confirm/README.md)

**The larger model improved average precision in every sampled decade.** On the ten decades that could supply 3,000 training volumes, the average rose from .221 to .279. Removing all predictors beginning with *democra* left .252. The richer result for a history of concepts is that this broader vocabulary travels less well across centuries.

## What the classifier learned

We predicted the presence of the noun *democracy* from the other words on a page. A positive label requires a body token tagged NN, NNP or NNS. The exact word is always removed from predictors at every POS. Pages are English with at least three sentences. The analysis covers 38,560 volumes in 13 decades, 12,861,821 eligible pages and 881,854 scored test pages, including 15,075 positives. All volumes came from the July democracy workset. This measures contextual association within that population. A page can discuss democracy without using the word, and the label says nothing about endorsement.

The fresh draw excludes all pilot IDs and bibliographic keys globally. There is one volume per key, with 200 test and 120 calibration books per decade. The pilot had used all available 1790s keys. Separate keys may still represent related editions. The models are PPMI elastic nets using only training vocabulary and marginals. Calibration chooses the regularization penalty and F1 threshold and supplies a logistic probability correction.

The first search tried 35 penalties and often stopped at the weakest one, including in all 13 full models. The results here come from a [longer search](penalty/README.md) that adds 30 weaker penalties. None of its 62 fits stopped at the new end. The books, splits and settings are otherwise the same, so this is a correction on the same test books, not a new confirmation. The original tables remain in `data/confirm_20261220/`.

| Training volume cap | Other pages per positive, up to | Removed | Mean average precision | Mean F1 |
|---:|---:|---|---:|---:|
| 500 | 1 | democracy | .221 | .285 |
| 2,000 | 1 | democracy | .256 | .316 |
| 3,000 | 1 | democracy | .263 | .318 |
| 3,000 | 3 | democracy | .279 | .333 |
| 3,000 | 3 | democra* | .252 | .304 |

Each of the ten decades has equal weight. Average precision (AP) describes how well the ranked list concentrates positive pages near the top. Mean page prevalence was 2.19%. At the chosen threshold the full model's mean precision was 31.4% and recall was 37.7%. These scores warrant caution when interpreting individual pages.

The combined AP gain was **.0583** with a 95% paired book bootstrap interval of **.0516 to .0651**. Increasing the volume cap at one negative added .0420. Sampling extra negatives at 3,000 added .0163. Increasing from 2,000 to 3,000 at one negative added only .0067. This favours expanding coverage across decades before doubling the volume cap again.

The chart includes the smaller 1800s, 1820s and 1830s pools. Volume counts are requested caps. Actual contributing counts at 3,000 ranged from 2,975 to 2,993. The 999 bootstrap resamples reuse identical test-book weights within each decade across models. Intervals are conditional on this training draw, calibration and workset. They exclude training-sample uncertainty. The decade-specific intervals are descriptive. The one for the 1800s, with only 800 training volumes, includes zero.

![Positive paired gains in all thirteen decades, with conditional book bootstrap intervals. The interval for the 1800s includes zero.](data/corrected_20261222/confirm/gains.png)

[Sampling audit](data/confirm_20261220/audit.csv) · [All 62 fits](data/corrected_20261222/confirm/metrics.csv) · [Paired intervals](data/corrected_20261222/confirm/intervals.csv) · [Ranked predictors](data/corrected_20261222/confirm/terms.csv)

## What changes over time?

Within a decade, the family-masked model retained **90%** of the full model's mean AP in the ten-decade comparison. To test how portable that vocabulary is, each source model read exactly the same destination books as its competitors. Divide each score by the corresponding destination model's own AP. Both models in each ratio use the same masking rule.

| Distance between decades | Directed pairs | Exact word removed | Whole family removed |
|---|---:|---:|---:|
| 10–20 years | 20 | 92.2% | 89.6% |
| 30–90 years | 44 | 78.5% | 71.8% |
| 100–160 years | 26 | 63.2% | 53.1% |

The longer search widens the drop with distance slightly. For the full models, average AP rose from .276 to .279 on a decade's own books and fell from .219 to .217 on other decades' books. The weaker penalties add detail that helps mainly within the decade.

These summaries use only the ten equal-cap decades. Pairs share sources and destinations. The distance bands are exploratory. For example, the masked 1860s model scored .120 on the 1990s books, compared with .287 for the masked 1990s model. Within-decade vocabulary remains informative after masking, yet transferring across long periods is harder. Genre, OCR, serials and shifting collections are plausible explanations alongside conceptual change.

![Across 338 comparisons, long-distance transfer generally weakens more when the democracy family is excluded.](data/corrected_20261222/confirm/transfer.png)

[All transfer scores](data/corrected_20261222/confirm/transfer.csv) · [Distance summaries](data/corrected_20261222/confirm/distance.csv)

## Which books put democracy in different company?

For 20,296 training volumes and 2,391 held-out volumes with at least two positive pages and a comparison page, subtract the word distribution on sampled negative pages from the distribution on positive pages within each volume. Normalize long s, combine POS variants, remove *democra* forms, weight by inverse volume frequency, normalize and project onto 25 singular vectors learned on training books. Fit k-means separately for each decade, varying the number of groups from three through seven. Repeat with common publishing words excluded as a sensitivity test.

In the filtered five-group fit for the **1860s**, 93 training volumes grouped around *Athens, Athenian, Athenians, Sparta, Solon* and 432 around *convention, Congress, Douglas, party, candidate, vote, platform, president, election*. These coexisting neighbourhoods are more informative than a single list for the decade.

![Classical terms appear together repeatedly through the 1900s. Electoral terms recur in the 1860s and in several later decades.](data/confirm_20261220/themes.png)

The word lists and three-marker threshold in this illustration were chosen after exploration. Counts measure recurrence across five related settings, not historical prevalence. Different forms of *Athens* and *party* can count separately. An absent theme may still be discussed. Publication terms dominate one unfiltered five-group cluster in the 1990s. Even after filtering, names of universities and publishers survive. Simple word exclusion cannot substitute for identifying references and back matter.

**The boundaries are uncertain.** For each period and vocabulary, refit the vocabulary, weights, projection and clusters on 12 random 80% training subsamples. Assign the same unseen volumes to the nearest centres each time. Compute the median adjusted Rand index over 66 pairs of assignments. One means identical partitions and zero indicates chance-level agreement. At five groups after filtering the median across decades was .432, ranging from .140 in the 1800s to .636 in the 1940s. The 1860s scored .375. Three groups had the highest median after filtering (.498), but no universal number of historical senses follows from that. Volume assignments also compress mixed uses into a single label.

For the paper, show the recurring terms alongside the sensitivity results. Next inspect representative books, distinguish bibliographies and serials, and compare within publication strata before making a substantive claim. A website could let readers choose a decade, number of groups and vocabulary filter, then inspect terms and sample sizes.

[All 650 group profiles](data/confirm_20261220/groups.csv) · [Stability by decade](data/confirm_20261220/stability.csv) · [Marker counts](data/confirm_20261220/themes.csv)

## Resource use

All 102 Slurm jobs and array tasks completed. They used 3.10 of 4.02 allocated CPU-hours (77.1%), including the probes. The extraction probe received two CPUs per one-CPU request, using 39.3%. Pairing two single-threaded processes increased utilization to 79.0% in the next batch and 81.7% in the main extraction. Matrix assembly used 90.5%, fitting 75.3% and clustering 74.2%. The initial transfer tests used 38.7%. Restricting element-wise calculations to nonzero coefficients while retaining all predictors in the denominator gave 74.6% in the next pair and 68.4% in the remaining batch. All 26 diagonal AP checks passed.

No more than 12 CPUs were allocated concurrently. These are standalone jobs. Short jobs can finish between Slurm memory samples. The small observed resident sizes do not establish safe limits for production DFM workers or Quarto. Neither the production store nor the paper was rebuilt. [Accounting](data/confirm_20261220/accounting.csv)

The longer search was a separate run of 26 tasks. It used 0.85 of 1.03 allocated CPU-hours (83%).


## SOLR and additional worksets

The [HTRC EF2 developer page](https://solr2.htrc.illinois.edu/solr-ef20/) loaded. The separate Workset Builder search example returned HTTP 503. The project’s direct SOLR stream returned complete results with longer timeouts. The [HTRC retirement notice for the earlier proxy](https://htrc.atlassian.net/wiki/spaces/COM/pages/43286644/Troubleshooting%2Band%2BFAQs) concerns a distinct service. These results establish what worked on 20 December 2026 only.

The 1790 democracy control returned 364 IDs in 49 seconds. The 1830 suffrage check returned 1,193 IDs, all present in the completed decade response. The single all-years suffrage request timed out at 550 seconds. Its partial response remains excluded. I chose suffrage and equality for a bounded 1830–1839 comparison. Each file passed checks for terminal EOF, nonempty distinct IDs and positive counts.

| English SOLR term | Distinct volumes | In July democracy workset | Missing from original cache and supplement |
|---|---:|---:|---:|
| Suffrage | 13,778 | 5,601 | 8,112 |
| Equality | 32,538 | 8,599 | 23,839 |

The two searches share 10,989 IDs. Out of 35,327 distinct volumes across them, 26,142 would require new files for complete coverage. No new EF books were downloaded. The raw SOLR worksets precede the catalogue, language, POS and page checks. Their overlap does not estimate how frequently the underlying concepts co-occur. Preserve additional bounded date windows first, then use matched samples with and without democracy to measure selection effects before committing to larger downloads.

[Coverage table](data/confirm_20261220/worksets.csv) · [Local suffrage list](exports/confirm-20261220/suffrage-1830s.csv) · [Local equality list](exports/confirm-20261220/equality-1830s.csv)
