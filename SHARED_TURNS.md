# Democracy, freedom and liberty in the 1910s and 1940s

Research notes for the [shared-books study](SHARED20.md) · [Exploratory plan](shared_turns/plan.md) · [Reproduce the analysis](shared_turns/README.md) · [Results](data/shared_turns_20261222/)

## Two different historical patterns

**1910s.** Democracy’s predictive vocabulary grows closer to that of **both** other nouns. Its overlap with freedom grows more. The advantage is visible when we pool pages across books, but it disappears when we ask which pages in a given book contain democracy. The 1920s take the vocabulary shift further.

**1940s.** The vocabulary shift is concentrated on the freedom side. The freedom model also identifies democracy pages better *within* books, even after excluding pages labelled with either of the two other nouns. The vocabulary gap recedes some way in the 1950s, while the predictive advantage on held-out pages grows further. Vocabulary similarity and predictive transfer peak at different times.

These windows were chosen after seeing the historical series. Treat all results as exploratory. In particular, the 1940s were already in the pilot.

**Main qualification from refitting.** The rise into the 1940s holds up much better than the claim that the 1940s were exceptional relative to the 1950s. Restricting the analysis to book-format volumes without a US government flag turns the peak into a plateau. In the 1910s, serials matter for the modest advantage in pooled prediction. [See the sensitivity checks below](#what-changes-when-we-retrain-the-models).

![War vocabulary accounts for a larger share of the 1940s shift. The freedom model leads within books in the 1940s, while the 1910s estimate is close to zero and slightly favours liberty.](data/shared_turns_20261222/shifts.png)

## What moves the vocabulary gap?

Use the books matching **all three searches**, five matched draws, and hide the three exact noun spellings. Define overlap as one minus Jensen–Shannon divergence (bits) on the normalised positive coefficient weights. The gap is democracy–freedom overlap minus democracy–liberty overlap. A positive change favours freedom.

| Change from the preceding decade | Democracy–freedom overlap | Democracy–liberty overlap | Net change in gap | Gap in the next decade |
|---|---:|---:|---:|---:|
| 1900s → 1910s | +0.0591 | +0.0274 | +0.0317 | +0.0384 in the 1920s |
| 1930s → 1940s | +0.0587 | +0.0003 | +0.0584 | +0.0778 in the 1950s |

The freedom-side gains are almost identical. **What distinguishes the two episodes is what happens to liberty.** In the 1910s liberty shares almost half the gain. In the 1940s it shares almost none. Hiding all three word families leaves changes of +0.0305 and +0.0533 respectively. Both increases also appear in the democracy-search and any-search samples, with both masks. The samples overlap.

### Which words matter?

For each spelling with positive weight shares *p* and *q*, credit it with ½[p log₂(1 + q/p) + q log₂(1 + p/q)] of the pair’s overlap. Credit zero if either share is zero. Sum over spellings to recover exactly 1 − JS. Difference the two overlaps and then the decades. This convention credits only shared words, so a word unique to one profile has no direct contribution. Its weight still affects normalisation. The [code](shared_turns/words.R) verifies the sums against the archived divergences for every comparison.

| 1910s contributor | Change in gap, bits | 1940s contributor | Change in gap, bits |
|---|---:|---|---:|
| fraternity | +0.00148 | fascism | +0.00268 |
| equality | +0.00143 | democratic | +0.00258 |
| socialism | +0.00120 | freedoms | +0.00215 |
| economic | +0.00116 | war | +0.00179 |
| lecky | +0.00112 | people | +0.00170 |

- *Fraternity*, *equality* and *lecky* still favour liberty in the 1910s, but by less than before. *Economic* gains on the freedom side in every one of the 25 cross-decade draw comparisons. The same is true of the net change for *party*. A shift away from a liberty association can look like a shift towards freedom in the net gap.
- *Fascism* and *war* move towards freedom in all 25 comparisons and return to near zero or a small liberty advantage in the 1950s. *People* keeps much of its 1940s contribution. *Dictatorships* moves in the opposite direction in the 1940s. Even related words need not behave alike.
- The [57 war-related spellings and 22 other spellings](shared_turns/terms.tsv) account for **3.2% and 13.9%** of the net 1910s change, respectively, versus **16.9% and 18.3%** in the 1940s. The two lists together account for about **55% of the subsequent decline** in the gap from the 1940s to the 1950s. This suggests a more temporary contribution from some of these words. The war list alone accounts for 3–13% of the 1910s increase and 12–18% of the 1940s increase across samples.
- The lists were fixed before these refits, after the original rankings were available. The second includes standalone terms such as *safe*, *world*, *four*, *speech*, *equality* and *democratic*. The 2020.03 page counts cannot show whether a particular phrase was used. These percentages measure a net contribution to a model comparison. They cannot measure how much history was caused by a war, a slogan or a particular person.

[Contributions by group](data/shared_turns_20261222/groups.csv) · [Leading spellings, components and draw counts](data/shared_turns_20261222/words.csv)

## What changes when we retrain the models?

Each row reports the **increase in the vocabulary gap since the previous decade**. The final column tests how far the 1940s result recedes in the 1950s. Removing words before training lets the models shift weight onto other clues. This asks a different question from allocating the original gap among words. For instance, the expressions list contributed positively to the 1910s rise, yet the rise gets slightly larger after refitting without those words.

| Model inputs | 1900s → 1910s | 1930s → 1940s | 1940s → 1950s |
|---|---:|---:|---:|
| Original three spellings hidden | +0.0317 | +0.0584 | −0.0150 |
| Also hide 57 war-related words | +0.0289 | +0.0489 | −0.0096 |
| Also hide 22 words in political expressions | +0.0343 | +0.0547 | −0.0213 |
| Keep only BK volumes without a US government flag | +0.0214 | +0.0474 | +0.0004 |
| Restrict volumes and hide both lists | +0.0270 | +0.0444 | −0.0010 |

**The two increases survive all four refits.** In each setting all five focal-decade gaps exceed all five preceding-decade gaps. Even with both word lists and the format restriction, roughly 85% of the 1910s rise and 76% of the 1940s rise remain. The restricted 1940s and 1950s gaps are 0.0703 and 0.0693 bits. The corresponding unrestricted values are 0.0928 and 0.0778.

**The 1910s prediction result is sensitive to serials.** Keeping the original models fixed and removing the 20 serials from 200 test volumes cuts the pooled AUC advantage of freedom from +0.0112 to +0.0021. Excluding only the two US government documents leaves it at +0.0114. The comparable 1940s change on excluding 19 serials is smaller, from +0.0460 to +0.0400. These are [evaluation-only exclusions](data/shared_turns_20261222/formats.csv). They tell us about the test set, without separately identifying how serials affect training.

**Retraining on the restricted books** puts the 1910s pooled AUC difference at −0.0031 and the within-book difference at −0.0214. In the 1940s the corresponding values are +0.0376 and +0.0171. Combining the volume restriction and both word lists still leaves a positive 1940s within-book estimate of +0.0131, but the fixed-model bootstrap interval spans zero (−0.0021 to +0.0291). The vocabulary shift is the more robust finding.

**Limits.** The catalogue distinguishes formats, including serials, and flags US government documents. It lacks a consistent genre classification. Removing these volumes also reduces the training set to 1,251–1,353 contributing volumes per draw, with 170–182 volumes for testing. The design cannot separate a format effect from a smaller sample or different topical mix. The next discriminating check would match that reduced sample size in the unrestricted corpus and vary serial inclusion separately, followed by close reading of representative publications where available.

[Gap changes](data/shared_turns_20261222/gap_changes.csv) · [Decade means](data/shared_turns_20261222/gap_means.csv) · [Refit scores and support](data/shared_turns_20261222/refit_scores.csv) · [Transfer](data/shared_turns_20261222/refit_transfer.csv) · [Transfer changes](data/shared_turns_20261222/refit_changes.csv)

## What holds up within the same book?

Use the freedom and liberty models separately to rank the **same** held-out pages for democracy. Subtract the liberty model’s ROC AUC from the freedom model’s. Each decade has 200 test volumes. The within-book calculation compares pages from the same volume, then weights each volume with both labels equally. The intervals resample those books 4,000 times, keeping the five trained models per noun fixed. They omit training and model-selection uncertainty.

| Decade | Pooled AUC gap | Mean within-book gap | 95% book bootstrap interval | Eligible books |
|---|---:|---:|---:|---:|
| 1900s | −0.0018 | −0.0209 | −0.0404 to −0.0031 | 200 |
| 1910s | +0.0112 | −0.0105 | −0.0286 to +0.0082 | 199 |
| 1920s | +0.0323 | +0.0156 | −0.0016 to +0.0324 | 200 |
| 1930s | +0.0206 | −0.0068 | −0.0214 to +0.0065 | 200 |
| 1940s | +0.0460 | +0.0247 | +0.0091 to +0.0396 | 198 |
| 1950s | +0.0683 | +0.0309 | +0.0137 to +0.0491 | 198 |

**Which comparisons drive pooled AUC?** In the 1910s, only 0.53% of positive–negative page pairs come from a single book. Comparing across books alone gives +0.0112. Restricting to same-book pairs gives +0.0054 if every pair counts equally, and −0.0105 if every eligible book counts equally. Both book composition and the weighting of prolific volumes deserve attention. Dropping any single volume keeps the pooled gap positive (+0.0090 to +0.0131). In the 1940s all three weightings favour freedom, and the pooled gap stays between +0.0395 and +0.0498 under every single-volume deletion.

**How much does the within-book result change?** From the 1900s to the 1910s, +0.0105 AUC (interval −0.0157 to +0.0369). From the 1930s to the 1940s, +0.0315 (+0.0113 to +0.0517). Excluding pages with either source noun label leaves a 1940s rise of +0.0272 (+0.0052 to +0.0504). On this common subset the model cannot gain from simply finding pages that contain both noun labels.

**Timing checks added after the first results.** The [twenty-decade comparison](data/shared_turns_20261222/context.csv) puts all three samples slightly on liberty’s side within books in the 1910s. All three favour freedom in the 1920s, liberty in the 1930s and freedom from the 1940s through the 1960s. Results vary again thereafter. There is no clean permanent within-book break in the 1910s.

Within the 1940s, the estimate is +0.0215 for volumes dated 1940–45 and +0.0297 for 1946–49. Within the 1910s no date group shows a clear within-book lead for freedom. The [date groups](data/shared_turns_20261222/dates.csv) are small, the dates are catalogue rights years, and models were trained on the entire decade. These checks cannot locate an event or distinguish a reprint from a contemporary argument.

[Pooled and within-book scores](data/shared_turns_20261222/baseline_transfer.csv) · [Changes and intervals](data/shared_turns_20261222/baseline_changes.csv) · [Pair weighting and volume deletions](data/shared_turns_20261222/pairs.csv)

## Run checks

All 360 new fits converged and none selected the last penalty. The audit checked hidden features, test page identities, positive counts and AUC. All 12 input checksums matched the local copies. The 15 two-CPU Rāpoi tasks used 10.42 of 10.78 allocated CPU-hours (96.7%), with 6.33 GiB maximum sampled memory per task. The slowest task took 29 minutes 20 seconds. [Slurm accounting](data/shared_turns_20261222/usage.csv)
