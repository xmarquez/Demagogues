# Predicting democracy in unseen books

Rāpoi pilot, 20 December 2026. The question is whether the other words on a page predict the presence of the noun *democracy*. This is a test of contextual association. It cannot tell us whether a writer endorses democracy or which meaning they intended.

**Recommendation.** Train a PPMI elastic net on up to 2,000 volumes per decade with up to three other pages from each volume per positive page. Fit a second model that removes the whole `democra*` family. Use a fresh set of bibliographic records to confirm both before drawing conclusions for the paper. Retain the original neighbourhood plot and use the transfer figure below as a companion.

## What changed when we used more books?

Mean scores over three nested draws in each of the four decades with room for 2,000 training volumes. AP is average precision, a measure of how well the ranking concentrates positive pages near the top. F1 uses a cutoff chosen on separate calibration books. The first three rows change only the volume cap. The last two are exploratory follow-ups on the same held-out volumes.

| Training volumes requested | Other pages per positive, up to | Removed | AP | F1 | Precision | Recall |
|---:|---:|---|---:|---:|---:|---:|
| 500 | 1 | democracy | .230 | .290 | .262 | .351 |
| 1,000 | 1 | democracy | .245 | .306 | .267 | .376 |
| 2,000 | 1 | democracy | .261 | .313 | .283 | .372 |
| 2,000 | 3 | democracy | .268 | .324 | .291 | .379 |
| 2,000 | 3 | democra* | .236 | .289 | .250 | .370 |

The 1790s had 1,077 training volumes available after reserving entire bibliographic records. At 1,000, AP rose from .230 to .233 with more negatives and fell to .215 with family masking. At the largest cap, more negatives improved mean AP in each of the five decades. The gains were small. F1 dipped slightly in the 1990s. Masking also removes terms like *Democrats*, which may reflect party politics.

Compare [size results](data/pilot_20261220/sizes.csv), [largest draws by decade](data/pilot_20261220/largest.csv), [individual fits](data/pilot_20261220/fits.csv) and [follow-up fits](data/pilot_20261220/followup.csv). Each decade and draw has equal weight. The draws share books, so the differences are descriptive.

- **Thresholds matter.** Across five decades at 1,000 volumes, the standard PPMI elastic net scored .195 F1 at 0.5 and .301 after choosing a cutoff on calibration books. Logistic recalibration lowered mean log loss from .404 to .066. Thresholds apply to raw scores, recalibration to probability metrics. At mean prevalence 1.84%, predicting absence everywhere already achieves 98.16% accuracy.
- **Model choice.** At that cap the three-negative elastic net led on AP (.253), followed by standard elastic net (.242), lasso (.241), binary features (.231), XGBoost (.229), family masking (.209) and unweighted counts (.186). Each method had three draws per decade. The XGBoost comparison covers one configuration. See [model results](data/pilot_20261220/models.csv).
- **Neighbourhood stability.** In the four later decades, the median of the within-decade median pairwise overlaps for positive elastic-net coefficients was 32.5, 41.5 and 66 terms at the three caps. Lists contain up to 100 terms. Bigger samples overlap more in the finite 2,600-volume pools. Repeat on disjoint samples before attributing this entirely to greater stability. [Overlap counts](data/pilot_20261220/stability.csv)

## How much transfers across time?

![For the same 1990s test books, average precision rises from .089 for a model trained in the 1790s to .235 for the 1940s and .286 for the 1990s.](data/pilot_20261220/transfer.png)

Read down a column to hold the test pages fixed. The 1830s model slightly outperformed the 1790s model on the 1790s test set, and the 1860s model did likewise on the 1830s set. Avoid assuming a smooth progression. The first 1,000-volume elastic-net draw supplied all five models. Every diagonal AP matched the corresponding original fit. Differences could reflect OCR, genre, publication mix, named entities and language change. [All 25 comparisons](data/pilot_20261220/transfer.csv)

## 4.5 — Do different books put democracy in different company?

For training volumes with at least two positive pages and one sampled negative page, subtract the volume's negative-page word frequencies from its positive-page frequencies after normalizing each set. Remove `democra*`, weight by inverse volume frequency, normalize, reduce to 25 dimensions and cluster volumes separately within each decade. Five groups were chosen for inspection. Each volume receives one group.

| Decade | Illustrative group | Volumes | Distinctive terms |
|---|---|---:|---|
| 1830s | Classical politics | 135 | Athens, Solon, oligarchy, Sparta |
| 1860s | US party conflict | 348 | convention, Douglas, slavery, Lincoln |
| 1940s | Regimes and parties | 349 | party, dictatorship, communist, socialism |
| 1990s | Electoral competition | 352 | parties, elections, opposition, parliamentary |
| 1990s | Publishing and references | 304 | press, university, eds, journal |

The last group is a useful warning. Bibliographies generate real associations, as do OCR variants such as *ariftocracy* and *conſtitution*. Across eight k-means runs on the same data, median adjusted Rand agreement ranged from .53 to .94. This measures sensitivity to initialization only. Group numbers have no common meaning across decades. [All groups and terms](data/pilot_20261220/clusters.csv)

Next, flag references and long-s forms, resample bibliographic records, vary the number of groups and compare held-out books within genre and year. Allow a volume to contain several kinds of usage by assigning individual **pages** to groups and estimating each book's mixture. EF counts lack token order, so individual occurrences on a page cannot be distinguished. For a paper website, pair the neighbourhood plot with clickable group terms, volume counts, masking controls and a transfer column for the selected decade. Check rights and metadata before publishing any examples.

## Corpus and validation

- The July workset contains 1,560,224 distinct IDs. The original cache has 1,561,742 files for 1,561,719 distinct IDs, of which 1,555,524 are in the workset. All 4,700 missing IDs were staged separately under `topup/` with SHA-256 hashes. Only the 326 needed in this draw were parsed from that supplement. The production cache remains unchanged. [Coverage before supplementation](data/pilot_20261220/coverage.csv)
- The March 2020 listing has 17,123,746 entries and includes the full workset. April 2025 has 18,805,496 entries but lacks 349 workset IDs. Keep releases separate. The local preservation bundle includes both ID and path lists, cache paths, the July worksets, sampled IDs, metadata and 2023 catalogue. The EF files themselves remain on Rāpoi scratch. Arrange durable storage before scratch expiry.
- Only 6,195 distinct cached IDs lie outside the workset. For *liberty*, *equality*, *republic*, *representation* and *suffrage*, distinguish “within books mentioning democracy” from “across books”. For the latter, draw a year/genre-stratified sample from the catalogue independently of keywords, intersect it with one release and index all terms in a single pass. The release manifests identify volumes but cannot tell us which words occur. The experiment bypasses the old sample size without expanding that underlying population.
- [Sampling audit](data/pilot_20261220/samples.csv) covers 12,277 volumes and 4,840,411 eligible pages. Reserve entire `ht_bib_key` groups across all periods, then retain one volume per selected calibration or test record within a decade. Each decade has 60 calibration and 100 test volumes. Distinct catalogue keys may still describe related editions. Training samples volumes and may include several volumes of the same record.
- Eligible pages have English language and at least three sentences. Labels use the case-insensitive body token *democracy* tagged NN, NNP or NNS. Remove that token at every POS. Retain alphabetic nouns, verbs and adjectives of at least two characters. Drop pages without usable features. Retain all remaining calibration and test pages, including 202,163 test pages across five decades. Training includes all positive pages and random negatives without replacement within volume. Actual contributing volumes ranged from 496–500, 992–998 and 1,987–1,996.
- Training alone determines the top 30,000 features and PPMI marginals. Calibration selects regularization by AP, or early stopping by XGBoost aucpr, then supplies the F1 cutoff and logistic probability mapping. The [four-fold split diagnostic](data/pilot_20261220/splits.csv) uses a separate balanced training subsample at fixed regularization. Under page splits 97.6–99.4% of assessment pages had a matching training bibliographic record. Book splits reduced overlap to zero. The AP effect varied in sign. Do not compare balanced-fold AP directly to natural-frequency AP.
- The grouped design runs in `pilot/`. The main pipeline retains its prior split design. Shared code now selects positive-page vocabulary after training selection, aligns weighting references to fitted predictors and fixes the probability direction for binary log loss. Recompute affected historical metrics before quoting them.

## Packages and resources

Six July failures reached LiblineaR prediction. The [package NEWS](exports/pilot-20261220/lib-candidate/LiblineaR/NEWS) records a fix in 2.10-25 for passing a stale feature count after dropping extra columns. The default tolerance changed too, and 2.50-1 upgraded the solver. Keep the explicit alignment guard and pin type 1 tolerance to .01. The pilot used separate processes, identical sparse raw-count inputs and two predictions per fit. Both 2.10-24 and 2.50-2 completed. Only 43 classifications changed (26 in the 1940s, 17 in the 1990s). The largest absolute F1 difference was below .00005. This does not establish the cause of the July failures. [Paired results](data/pilot_20261220/versions.csv)

Use 2.50-2 for the next candidate image, then test the original large prediction cases and crew smoke job before promoting it. Keep the July image and lockfile for replication. The candidate installation was isolated. No other libraries were upgraded.

Slurm used 65.2% of 3.14 allocated CPU-hours including downloads, a failed launch with the retired runtime and two failed smoke tasks before the XGBoost fix. Successful extraction used 82.4%, primary fits 62.2%, follow-up fits 76.2% and paired SVM tests 89.7%. These are ratios of summed TotalCPU to summed elapsed seconds × allocated CPUs. [Slurm accounting](data/pilot_20261220/accounting.csv)

Primary fit jobs requested two CPUs and 32 GB each. The largest sampled batch MaxRSS was 4.77 GiB. Slurm can miss peaks on short tasks. Virtual memory was unlimited in these pilot fit shells. The pipeline has different DFM builds and Quarto/V8 reservations. Keep 80 GB for those large workers and 96 GB for the coordinator pending separate telemetry. The updated crew defaults remain untested end to end. See [HPC.md](HPC.md).

[Reproduction commands and checksums](pilot/README.md)
