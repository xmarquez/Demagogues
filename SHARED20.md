# Shared books, 1820s–2010s · research notes

[Explore the results](docs/shared-books.html) · [Frozen questions](shared20/protocol.md) · [Reproduction guide](shared20/README.md) · [Aggregate tables](data/shared20_20261222/)

## What the extra decades tell us

- **Timing.** In books matching all three searches, the gap favouring freedom was −0.0024 bits in the 1900s, +0.0293 in the 1910s, +0.0384 in the 1920s and +0.0345 in the 1930s. Starting with the 1910s, every decade favours freedom in each of the three samples under the primary settings. Earlier decades vary in sign. The 1860s already show a positive gap. The timing is descriptive.
- **The 1940s peak.** In the primary sample the gap reaches +0.0928 bits. From the 1930s to the 1940s, democracy–freedom divergence falls from 0.755 to 0.696. Democracy–liberty divergence holds near 0.79. This distinction matters for interpreting the peak. The design cannot identify a wartime cause.
- **Liberty and freedom.** Their mean divergence rises from 0.6302 to 0.6908 bits across the two groups of new decades. Even so, their vocabularies remain the closest pair by mean divergence in every sample and decade (60 of 60). This holds under both settings for hidden words and both ways of pairing training draws.

See [decade gaps](data/shared20_20261222/gaps.csv) and [pairwise results](data/shared20_20261222/similarity.csv).

## How large is the shift?

Use each noun’s positive elastic-net coefficients, pooled by spelling and scaled to sum to one. Compute the Jensen–Shannon divergence in bits between democracy and liberty, then subtract that between democracy and freedom. Positive values favour freedom. Average comparisons within each decade first. Give every decade equal weight.

The six pilot decades (1830s, 1860s, 1900s, 1940s, 1970s, 2000s) informed the questions. Exclude them from the following [pre-specified comparison](data/shared20_20261222/contrasts.csv). The early group comprises the 1820s, 1840s, 1850s, 1870s, 1880s, 1890s, 1910s, 1920s and 1930s. The later group comprises the 1950s, 1960s, 1980s, 1990s and 2010s.

| Books | Hidden | Training draws | Early | Late | Change | Change dropping one decade |
|---|---|---|---:|---:|---:|---:|
| All three searches, primary | Three spellings | Same | 0.0073 | 0.0665 | +0.0592 | +0.0562 to +0.0634 |
| All three | Three families | Same | 0.0070 | 0.0678 | +0.0608 | +0.0570 to +0.0644 |
| All three | Three spellings | Different | 0.0064 | 0.0479 | +0.0415 | +0.0385 to +0.0460 |
| All three | Three families | Different | 0.0066 | 0.0471 | +0.0405 | +0.0376 to +0.0445 |
| Democracy search | Three spellings | Same | 0.0087 | 0.0654 | +0.0567 | +0.0513 to +0.0622 |
| Any search | Three spellings | Same | 0.0003 | 0.0543 | +0.0541 | +0.0487 to +0.0610 |
| Any search, sufficient support | Three spellings | Same | 0.0206 | 0.0543 | +0.0337 | +0.0283 to +0.0406 |

- The primary gap favours freedom in 4 of 9 early and 5 of 5 late decades. The last column shows sensitivity to decade selection. It gives no estimate of sampling uncertainty.
- Hiding all three word families changes the estimate little. Pairing models from different draws reduces the estimated shift by roughly a third. Five matched comparisons and twenty ordered cross-draw comparisons use the same five draws. Books can recur across draws and samples.
- Cosine similarity corroborates the direction. Its primary signed gap moves from −0.0014 to +0.0489. Counting overlap in the top 50 gives weaker evidence. The mean difference rises from −0.64 to +0.28 words, with only 3 of 5 later decades positive. A cutoff discards much of the information in the weights.

## Additional checks for interpretation

**Prediction on held-out pages.** As an exploratory check, rank the same test pages for democracy using either the freedom model or the liberty model. With the three spellings hidden and all three searches required, freedom wins on both ROC AUC and average precision in all eleven decades from the 1910s through the 2010s. In the 1940s, AUC is 0.807 for freedom, 0.761 for liberty and 0.890 for democracy itself. All three models score the same 62,748 pages, including 1,979 democracy pages. Pages can contain both source and destination nouns. The website also offers a source-absent check, where the two source models score different subsets.

To reproduce this comparison from the project root, use the [transfer table](data/shared20_20261222/transfer.csv).

```r
transfer <- read.csv("data/shared20_20261222/transfer.csv")
d <- subset(transfer, frame == "intersection" & target == "democracy" & scope == "all")
p <- merge(subset(d, source == "freedom"), subset(d, source == "liberty"),
           by = "year", suffixes = c("_freedom", "_liberty"))
stopifnot(all(p$pages_freedom == p$pages_liberty), all(p$hits_freedom == p$hits_liberty))
with(p, data.frame(year, auc_gap = roc_freedom - roc_liberty, ap_gap = ap_freedom - ap_liberty))
```

**Which words?** In the 1940s, *equality* appears among the top 50 for all three nouns in all five matched draws. *People* appears in both democracy and freedom lists five times and in both democracy and liberty lists twice. See the [rankings](data/shared20_20261222/rankings.csv). Co-occurring topics and formulaic phrases can also make words predictive. The page counts do not identify an author's intended meaning.

**Can the models distinguish liberty from freedom?** On 1940s test pages containing exactly one of these two nouns, direct pair classification has mean AUC 0.750. Averaging within the 179 books contributing both kinds of page gives 0.658. This is a separate task with the three exact spellings hidden. See [performance](data/shared20_20261222/performance.csv).

## Sample and audit

- The extension covers 185,427 distinct selected volumes representing 177,173 catalogue records. None of these records appears among the 79,429 pilot records. The [design table](data/shared20_20261222/design.csv) reports search counts and overlap. Each sample and decade has five training draws of 1,500 records, 120 calibration records and 200 test records held fixed across draws. Each draw selects one eligible volume per record. The three samples overlap and are conditioned on searches.
- With all three searches required, the eligible volume count falls from 59,894 in the 2000s to 5,201 in the 2010s. Treat that endpoint cautiously. In the any-search sample, six decades have fewer than 150 democracy test pages (1820s, 1830s, 1850s, 1860s, 1880s, 1890s). Four enter the early contrast. Excluding them leaves five early and five late decades in the last row above.
- All 4,500 fits converged. The total includes 1,080 corrected pilot fits, 270 new pilot fits hiding all families and 3,150 fits for the additional decades. The audit covered 12,600 [draw comparisons](data/shared20_20261222/similarity_draws.csv). Of [27 selections at the last penalty](data/shared20_20261222/last_penalty.csv), 19 concern direct pair classification and eight concern democracy in the any-search sample. None affects the primary comparison. All occur by the 1870s.
- **Operational change.** The original rsync module failed after selection. A [second source for the same release](HTRC_TRANSFER.md) supplied all 27,427 missing files. Two processing waves retained the frozen memberships, with no substitutions. The analysis used no decades before 1820.
- **Rāpoi.** [Final accounting](data/shared20_20261222/accounting.csv) includes the failed first transfer attempt and 527 completed tasks. Used 103.01 of 109.04 allocated CPU-hours (94.5%). The 105 extension fitting tasks achieved 96.7% CPU efficiency, extraction 85.3% and pilot checks 92.5%. Largest sampled fitting task memory was 9.87 GiB. Accounting samples can miss short peaks.
