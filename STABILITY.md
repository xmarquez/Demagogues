# How many books does a history of democracy need?

20 December 2026 · [Design](stability/protocol.md) · [Reproduction guide](stability/README.md) · [Earlier confirmation](CONFIRMATION.md)

**Use 3,000 training volumes where feasible for the paper.** The additional thousand buys a modest improvement in page prediction and a substantial improvement in how consistently the same words appear. Across pairs of samples with no shared bibliographic records, the average divergence between models of the same decade fell by about a quarter. The improvement appeared in all 15 pairs.

## Prediction on unseen books

Adding a thousand training volumes improved the ranking of pages containing the noun *democracy* in all ten decades. The average gain was small. With up to three negative pages per positive during training, **2,000 volumes achieved .2713 mean average precision and 3,000 achieved .2761**. The paired difference was .0048, with a 95% test-book bootstrap interval of .0020 to .0077. The 1880s showed the largest difference at .0154. Eight of the ten decade-specific intervals included zero.

| Training cap | Mean training pages | Average precision | Precision | Recall | F1 |
|---:|---:|---:|---:|---:|---:|
| 2,000 | 50,043 | .2713 | .2992 | .3814 | .3293 |
| 3,000 | 74,685 | .2761 | .3114 | .3658 | .3284 |

The smaller model used about one third fewer training pages. F1 changed little at the thresholds selected on calibration books. These are equally weighted means of decade scores. The evaluation used 636,082 pages in 2,000 test volumes, with 12,826 positives, from the frozen July democracy workset. A high-ranked page is a candidate for inspection. The label records a word occurrence and says nothing about endorsement.

![Change in average precision for 2,000 versus 3,000 training books, including the paired uncertainty by decade.](data/stability_20261220/precision.png)

The 2,000 volumes are the first 2,000 in each original training draw. Each decade retains its 120 calibration and 200 test volumes, with natural page balance. All 3,000-volume refits reproduced the original test estimate and 999 bootstrap values per decade within 1e-8. The intervals are conditional on training and calibration. This is a follow-up using the same test books. It provides no independent replication on new test books.

[Comparison by decade](data/stability_20261220/comparison.csv) · [All comparison fits](data/stability_20261220/comparison_fits.csv)

## Which words recur?

In three decades, five fresh draws of 3,000 records each supplied nested samples of 500, 1,000, 2,000 and 3,000. The 45,000 training selections involved 35,378 distinct volumes. Each fit learned its own 30,000-feature vocabulary and PPMI weights from the training pages. Calibration selected the elastic-net penalty. The exact word *democracy* was excluded at every part of speech. Other words from the same family were allowed. Positive coefficients were normalized to unit mass and summed across parts of speech for each word.

Each pair of models supplies two views of stability. The shared top 50 count tracks how many leading words reappear. Jensen–Shannon divergence uses the whole positive distribution. Zero bits means identical distributions and one bit means disjoint support. We also computed the cosine similarity of the weights, a rank correlation on the union of the top lists and the entropy of each distribution.

| Training cap | Shared words out of 50 | Rank correlation | Weight cosine | Divergence in bits | Entropy SD in bits |
|---:|---:|---:|---:|---:|---:|
| 500 | 17.3 | −.180 | .552 | .633 | .478 |
| 1,000 | 23.5 | .078 | .627 | .569 | .441 |
| 2,000 | 28.9 | .303 | .731 | .445 | .172 |
| 3,000 | 34.0 | .508 | .829 | .315 | .081 |

Each row averages the three decades equally. The first four measures compare all ten pairs of five draws in each decade. Entropy SD is the mean of three within-decade standard deviations. Rank correlation uses the union of the two top 50 lists, assigning missing words rank 51. This convention can produce a negative correlation when lists share few words, even without any reversal among shared words.

![Larger training samples increase top-word agreement and reduce divergence, including in pairs with no shared bibliographic records.](data/stability_20261220/stability.png)

The actual level of entropy also shifts with training size. The mean fell from 8.40 to 8.02 bits between 2,000 and 3,000 as the mean number of words with positive coefficients fell from 638 to 509. Changes in which words receive nonzero coefficients and how strongly they are weighted can change measured diversity. **Hold the training cap constant for comparisons of historical diversity**, and report smaller, matched samples for early decades.

## Checking the influence of shared books

Random draws share more books in the smaller historical collections. At 3,000 volumes the average pair shared 1,307 bibliographic records in the 1860s, 225 in the 1940s and 64 in the 1990s. In the 1860s alone, shared records rose from 29% of the 2,000-volume sample to 44% at 3,000. To check how much this matters, we also made five random splits per decade into pairs with no common bibliographic key, using the already extracted pool. Different pairs can reuse keys. All fits share the same calibration and test sets within each decade. Other editions can have different keys. Treat the comparisons as descriptive.

| Disjoint training pairs | Shared at 2,000 | Shared at 3,000 | Divergence at 2,000 | Divergence at 3,000 |
|---|---:|---:|---:|---:|
| 1860s | 24.2 | 29.0 | .607 | .497 |
| 1940s | 34.4 | 36.2 | .347 | .246 |
| 1990s | 27.6 | 30.4 | .424 | .296 |
| Mean | 28.7 | 31.9 | .459 | .346 |

At 3,000 the 1860s divergence rose from .395 in the original draws to .497 in the disjoint pairs. Shared books can make the neighbourhood look more reproducible. The larger cap still helped. Within each disjoint pair, divergence fell by .076 to .157 bits when the samples expanded from 2,000 to 3,000. Top-50 agreement rose in 13 pairs, tied in one and fell in one. Keeping parts of speech separate gave the same direction of change in mean divergence, from .486 to .370.

## What might be changing historically?

At 3,000, *liberty* was among the top 50 in all five 1860s draws, both *liberty* and *freedom* appeared in all five 1940s draws, and only *freedom* of the two appeared in any 1990s draw. The same pattern appeared in the ten additional fits per decade made for the disjoint-pair check. *Arsenal* appeared in all five 1940s lists and no others. *Participatory* appeared in all five 1990s lists and no others.

![At 3,000 volumes liberty is a recurring predictor in the first two decades, freedom in the last two.](data/stability_20261220/recurrence.png)

These examples were selected after seeing the results. The rankings reflect positive conditional associations with pages containing the noun *democracy* within books in the democracy workset. A term can miss the top 50 while remaining common. Compare frequencies, publication mix and representative books before inferring a shift in meaning.

Mean cross-decade divergence was .698 bits for the 1860s and 1940s, .754 for the 1860s and 1990s, and .492 for the 1940s and 1990s. Each comparison averages 25 pairs at 3,000. All exceeded the disjoint within-decade means of the two periods being compared. The gaps span 50 to 130 years. We have yet to establish whether adjacent decades are distinguishable. Differences in publication mix, OCR quality and bibliographic coverage remain plausible contributors.

[All fits](data/stability_20261220/fits.csv) · [Pair comparisons](data/stability_20261220/pairs.csv) · [Within decades](data/stability_20261220/within.csv) · [Between decades](data/stability_20261220/between.csv) · [Word recurrence](data/stability_20261220/support.csv)

## Production decision

For a separate `democracy_v2` run, retain the frozen workset, independent book-level roles, training-only PPMI and elastic net. Use five replicates at 3,000 with up to three negatives per positive, reserve calibration and test books first, and repeat with the democracy family masked. Record the shared keys and report the recurrence of each leading term. For the next check, compare adjacent decades with disjoint within-decade pairs at equal sample size, including a period with enough unique keys to support the full design. Where books are scarce, run matched smaller comparisons and show the actual number of contributing books. The present experiments left the production pipeline and its store unchanged.

## Rāpoi resource use

All 41 tasks finished. They consumed 2.69 of 3.41 allocated CPU-hours (79.0%). Main extraction used 77.2%, matrix assembly 83.9%, stability fits 89.7% and disjoint fits 89.2%. The short comparison jobs used 64.0%, so grouping multiple fits per task is preferable for future runs. Peak simultaneous allocation was 14 CPUs including the separate two-CPU workset sync. The largest sampled batch RSS was 8.39 GiB with a 24 GiB request. Short jobs can escape memory sampling. These limits describe the compact sparse matrices in this study and should be tested separately for production workers. [Slurm accounting](data/stability_20261220/accounting.csv)
