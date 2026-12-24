# Democracy in context, 1700–2019

Rāpoi run of 20 December 2026 · [Offline explorer](data/v2_20261220/explorer.html) · [Reproduction guide](v2/README.md) · [Settings](config/runs/democracy_v2.yml)

**Use elastic net for the main historical series.** It ranked pages containing the noun *democracy* ahead of other pages more effectively than naïve Bayes in all 19 decades with a 3,000-volume cap. It also led XGBoost in each of the three decades where we ran both. Its signed coefficients let us inspect which words contribute to the prediction.

## What the classifiers learned

The table shows average precision (AP) on unseen books, averaged over five training draws. Higher AP means pages containing the noun tend to rank nearer the top. Only 26,108 of 1,657,275 scorable test pages across the 32 decades contain the noun, so a classifier that always predicts absence would get about 98.4% accuracy. AP is more informative here. Each comparison uses the same test books within a decade and removes the exact word *democracy* from all predictors.

| Benchmark | Elastic net | XGBoost | Multinomial naïve Bayes |
|---|---:|---:|---:|
| 1860s | .213 | .194 | .151 |
| 1940s | .329 | .307 | .223 |
| 1990s | .316 | .291 | .168 |
| **Equal-weight mean** | **.286** | **.264** | **.181** |

Across the 19 decades from the 1830s through the 2010s, mean AP was **.261** for elastic net and **.149** for naïve Bayes. Mean F1 was .321 and .224 respectively. Removing every predictor beginning with `democra` (including *democratic* and *democrat*) lowered mean AP to **.234** and **.141**. The remaining vocabulary still helps identify relevant pages. The restriction applies only to predictors. The label remains the occurrence of the noun.

These comparisons cover the complete modelling choices, including feature weighting. Elastic net uses positive pointwise mutual information and the other models use counts. XGBoost was limited to the three benchmarks with exact removal. It contributes prediction scores only. The earlier [pilot](PILOT.md) also tested an SVM.

## Two ways of seeing historical change

![Recurrence of liberty and freedom in the top 50, and comparisons of adjacent decades with disjoint samples from the same period](data/corrected_20261222/v2/neighbourhoods.png)

**The overlap between liberty and freedom is historically interesting.** With exact removal, *liberty* made the top 50 in two, one and four of the five draws in the 1840s, 1850s and 1860s. *Freedom* made none. *Liberty* appeared in all five draws from the 1900s through the 1930s, and *freedom* in all five from the 1930s onward. From the 1980s through the 2010s, *freedom* appeared every time and *liberty* never did. That late contrast persists with the whole word family removed. These counts measure recurrence among a model's strongest positive predictors. A word can fall below rank 50 while remaining frequent.

**Adjacent decades differed more than disjoint samples from the same decades in all 16 comparisons with this check.** Mean Jensen–Shannon divergence was .583 bits between periods and .544 bits within periods, a difference of .039 bits. The largest gap was between the 1850s and 1860s (.077 bits), closely followed by the 1880s and 1890s (.074 bits). The smallest was between the 1980s and 1990s (.008 bits), so the evidence for change there is weak.

We summed positive elastic-net coefficients across parts of speech for each spelling and normalised the weights to sum to one. Divergence uses the full union of weighted words, including words that fall outside the figure's top 50. Zero bits indicates identical distributions and one bit indicates no shared support.

- The [adjacent comparisons](data/v2_20261220/adjacent.csv) cover all 31 transitions under both removal rules, using the original penalty search. The [16 transitions in the lower panel](data/corrected_20261222/v2/adjacent.csv) use the longer one. Each pair uses the smaller training cap, refitting on a subset where needed. Each between-period estimate averages all 25 combinations of the two sets of five draws.
- Ordinary within-period estimates average the ten pairs of draws in each decade. Shared books can make these draws unusually similar. On the 16 transitions in the lower panel this method gave a larger average gap of .076 bits.
- The [disjoint check](data/corrected_20261222/v2/disjoint.csv) uses five pairs per decade from the 1850s onward, each with two training sets of 3,000 distinct bibliographic records and no shared record within a pair. The reference for a transition averages both decades' results. We ran this check for exact removal only.

Training records can recur across pairs. Draws within a decade share calibration books, while comparisons between decades use different calibration books. Neighbouring transitions also share an endpoint. These are descriptive results. Changes in publication mix, genre, digitisation or OCR quality could contribute to the pattern. The next useful test is to compare similar books across decades, then inspect groups of pages associated with *liberty*, *freedom* and both terms. The current study measures predictive associations within the democracy workset and cannot establish a change of meaning on its own.

## Sample and evaluation

The frozen July English democracy workset supplied **236,183 distinct selected volumes** across training (228,472 in the union of draws), calibration (2,890) and testing (4,821). The extraction counted 77,059,018 eligible pages and 1,488,442 positives. The ongoing 13-term download contributes no data to this run.

Training, calibration and testing are separated by bibliographic record. Each training draw selects one volume per record. The 1860s, 1940s and 1990s preserve the [stability study](STABILITY.md) splits. Those records were reserved before allocating other records to their earliest eligible decade. The benchmarks therefore check reproducibility on previously examined data. With the original penalty search, all 15 elastic-net AP values agreed with that study to within 0.00000001.

For the 19 largest decades we used up to 3,000 training volumes per draw, 120 calibration books and 200 test books. Earlier decades have training caps of 20 to 1,500. The 1700s have only 11 test books and 23 positive test pages. Compare early results cautiously. Prevalence also affects AP across decades.

Eligible English body pages have at least three sentences. The positive label uses noun tags NN, NNP and NNS. We strip the exact word under all tags, retain alphabetic nouns, verbs and adjectives of at least two letters, and exclude empty feature pages. Training uses up to three negative pages per positive from the same volume. Calibration and test pages retain their observed class mix. The vocabulary is limited to 30,000 training features.

The elastic net uses alpha .5 and selects the penalty by calibration AP. The first search tried 35 penalties and usually chose the weakest. The elastic-net results here come from a [longer search](penalty/README.md) that adds 30 weaker ones. The other models are unchanged. Multinomial naïve Bayes uses add-one smoothing. XGBoost uses depth six and learning rate .05 with early stopping on calibration PR AUC. Calibration also supplies the F1 threshold and probability correction. [Individual evaluations](data/v2_20261220/metrics.csv) include 655 primary fits and 140 additional fits to match training caps. Disjoint references are separate. See [mean scores](data/v2_20261220/performance.csv), [sample counts](data/v2_20261220/coverage.csv) and [word recurrence](data/v2_20261220/support.csv) from the original search, and the [scores](data/corrected_20261222/v2/scores.csv) and [recurrence](data/corrected_20261222/v2/support.csv) from the longer one.

## Computing and checks

The opt-in `democracy_v2` workflow uses separate stores and leaves the default `full_democracy` graph intact. All 32 period outputs and 14 new controls completed. Three control periods came from the stability archive. All 112 transferred files checked against their Rāpoi SHA-256 digests.

[Slurm accounting](data/v2_20261220/accounting.csv) recorded 16.63 CPU-hours used out of 22.72 allocated (73.2%). Completed tasks averaged 75.4% efficiency, including extraction at 72.8%, matrix assembly at 89.9%, models at 87.6% and controls at 86.3%. Seven slow extraction tasks were cancelled and rerun. Slurm recorded very little CPU time for the cancelled attempts. Concurrency peaked at 174 v2 CPUs. The largest sampled resident memory was 10.07 GiB. This measurement applies to the sharded workflow and does not establish safe limits for the older DFM workers.

The explorer runs locally from a single HTML file. No book-level files are embedded. It still shows the original penalty search. The [reporting pipeline](v2/publish.R) regenerates the tables, figure and explorer independently of the paper.
