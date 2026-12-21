# The company democracy keeps

[Compare democracy, liberty and freedom in the expanded study](data/v5_20261221/index.html) · [Notes on the new samples](DEMOCRACY_V5.md)

[Explore the four readers and conditional experiments](data/v4_20261221/index.html) · [Conditional findings](v4/contexts.md) · [Reproduction and methods](v4/README.md)

**All four readers now cover every decade from 1700–1709 to 2010–2019.** There are five draws per reader and decade, for 640 evaluations. The separate conditional experiment has 472 evaluations across ten terms, two removal rules and four models. All files are local. The website works as a standalone HTML document.

## Which model predicts democracy most successfully?

For a consistent sample size, start with the 19 decades from the 1830s through the 2010s. Each draw selected 3,000 training volumes, with 120 separate calibration books and 200 test books per decade. Volumes without usable training pages contribute no rows. All readers use the same book assignments. Each decade carries equal weight.

| Classifier | Mean average precision | Mean F1 | Mean ROC AUC | Decades leading on AP |
|---|---:|---:|---:|---:|
| XGBoost | .2700 | .3232 | .8941 | 14 |
| Linear SVM, LiblineaR | .2584 | .3189 | .8903 | 3 |
| Elastic net | .2578 | .3159 | .8972 | 2 |
| Naïve Bayes | .1598 | .2335 | .8445 | 0 |

XGBoost most often ranked positive pages near the top. Elastic net had the highest mean ROC AUC and provides signed coefficients. The linear SVM was competitive across these decades and had the highest average precision when we weighted all 32 decades equally (.252). The 13 earliest decades have training caps from 20 to 1,500 volumes. In the 1700s there are just 23 positive pages in 11 test books. The website shades the smaller samples and shows the number of positive pages and the range of AP over the five draws.

Overall the fixed test sets contain **1,657,275 scorable pages from 4,821 volumes, including 26,108 positive pages**, counted once each. Average precision (AP) measures how effectively the ranking puts positive pages first. Prevalence affects AP, so changes over time can also reflect changes in the use of the word itself. Training draws overlap and share the same calibration and test books.

These are matched comparisons on the historical [v2 sample](DEMOCRACY_V2.md). The [v3 tuning study](DEMOCRACY_V3.md) used a different set of 1,200 assessment books. We selected fixed settings informed by v3 to keep the reader definitions comparable over time. We reused previously examined books and do not claim a new independent validation.

## An example of different readers

On the website, leave *liberty* and *freedom* pinned, set the word type to all, and switch readers.

- From the 1910s through the 2010s, *freedom* appears among the top 50 for every draw of all four readers. Their accounts of the earlier period differ. In the 1830s naïve Bayes puts *freedom* in the top 50 in all five draws. None of the other three does.
- *Liberty* appears in every reader's top 50 in all five draws in the 1940s. By the 1980s elastic net has dropped it from all five lists, while XGBoost still uses it in all five. In the 2010s the SVM retains it in three draws and the other readers in none.

The difference matters for the original idea of models as readers. XGBoost measures the gain from a split, which can occur in either direction. Naïve Bayes describes differences between two word distributions. Elastic net and the SVM use positive linear weights. Losing a top-50 place need not imply a decline in frequency. The site allows selection of nouns, adjectives or verbs, ordering by historical peak, inspection of median ranks, and CSV download.

## What changes when the page mentions Marx?

The separate context classifier improved over the shared-weight baseline in 56 of 59 comparisons. The mean gain was .0191 AP. A pooled classifier with interactions also improved in 56 comparisons, by .0024 on average. With all words beginning with *democra* removed, the separate model retained 56 improvements and the average gain rose to .0228. The two removal rules used the same test pages.

The 1970s offer a concrete example. With the family removed, the strongest positive interaction terms for Marx were *dictatorship* and *socialism*. For Aristotle they were *oligarchy* and *Athens*. For education the strongest was *Dewey*. Inspecting references and publication types is important, especially for Tocqueville, where *America* may occur in the title of a cited book. The 1860s Marx comparison has too few records. The site shows it explicitly as unavailable.

The [conditional report](v4/contexts.md) covers sampling, uncertainty, the full results and the limits on interpretation. The conditional models use separate bibliographic splits of the v2 training pool and a shared binary vocabulary. Their AP values are comparable within a given case and should be kept separate from the overall four-reader scores.

## Model settings and compute

- All four models exclude the exact target word under every part of speech. They share a training-only vocabulary capped at 30,000 word and POS pairs. Positive pages have the noun tag NN, NNP or NNS on an English body page with at least three sentences.
- Elastic net uses PPMI and alpha .1. LiblineaR 2.50-2 uses a length-normalised PPMI matrix, type 1 and cost .1. Naïve Bayes uses log term frequency and smoothing .1, with positive probability differences for the map. The fixed Bayes recipe was chosen for comparability instead of repeating the 144-setting search for each decade.
- XGBoost uses depth 7, learning rate .025, row fraction .8, column fraction .3, L2 penalty .5 and minimum child weight 1. The ceiling was 600 rounds with patience 35. Eighteen of 160 selected round 600. The displayed gain is restricted to the trees used for prediction.
- Rāpoi completed 381 Slurm array elements. Accounting recorded **23.82 CPU-hours used of 27.97 allocated (85.2%)**, with a peak of 190 CPUs. Full XGBoost fits used 88.3%, compared with about 48% in v3. Linear models used 81.6%, extraction 80.0% and the two conditional passes 87.4% and 84.0%. Preparation remains the least efficient stage at 53.3%. The independent workset synchronisation is excluded.

[Per-draw scores](data/v4_20261221/scores.csv) · [Decade means](data/v4_20261221/performance.csv) · [Word recurrence](data/v4_20261221/support.csv) · [Rankings](data/v4_20261221/rankings.csv) · [Slurm accounting](data/v4_20261221/accounting.csv)
