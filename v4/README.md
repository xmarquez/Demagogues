# Four readers and conditional prediction

[Open the single-file website](../data/v4_20261221/index.html) · [Findings](../DEMOCRACY_V4.md)

Run from the project root. The two analyses use frozen [v2](../v2/README.md) and [v3](../v3/README.md) data. They do not write to a production targets store, render the paper or require SOLR. The new Rāpoi run lives in `/nfs/scratch/marquexa/democracy-v4-20261221`. The local private archive is `exports/v4-20261221`. Keep the archives unchanged for reproducibility.

## Regenerate the site locally

With the fitted RDS files and Slurm ledger under `exports/v4-20261221/results`, run the following. The website uses embedded data and works offline. Only aggregate tables are embedded. No external requests are needed. Rebuilding the site alone needs the aggregate CSVs, the template, stylesheet, script and jsonlite.

```powershell
Rscript v4/report.R main context masked
Rscript v4/accounting.R
Rscript v4/view.R
Rscript v4/check.R
node v4/check.js
```

The last command exercises the distributed script against a simulated document. Check appearance separately in a browser. The full page is `data/v4_20261221/index.html`. The fragment `#view-contexts` opens the conditional tab. The CSV export button downloads the current rows for all decades. Entries that miss the top 50 have zero displayed share even when lower-ranked coefficients are nonzero.

## Reproduce on Rāpoi

1. Use `Rscript v4/design.R` to derive the conditional split from the v3 census and `Rscript v4/schedule.R` to generate a batch script from `democracy_v4_resources()` in `cluster_resources.R`. Reuse the archived split for exact replication. Seeded record assignments use R ordering and the original Windows locale. The private TSV contains bibliographic IDs. The public design table contains counts only.
2. In a new private scratch directory stage the v4 source directory. Put `exports/v4-20261221/context.tsv` and `data/v4_20261221/design.csv` in its `v4/` subdirectory, and `exports/v4-20261221/submit.sh` in the new root. Keep shell scripts in LF format. Symlink `frozen` to the v2 scratch root, `prior` to the v3 scratch root and `lib-candidate` to the isolated LiblineaR 2.50-2 library in the pilot. Check availability of the original March EF cache, the v2 anchor link and the archived Apptainer image. Neither an R package update nor a fresh catalogue request is required.
3. Run `bash submit.sh` from the new root. It expects to create fresh directories. The archived run was submitted in stages as capacity allowed. Each Slurm task requests two CPUs and handles two independent fits or extraction streams concurrently where possible. The second conditional pass has the same split, page sample and initial vocabulary, then drops all columns beginning with democra. After checking completion, save `sacct -nP -j JOB_IDS -o JobID,JobName,State,ElapsedRaw,AllocCPUS,TotalCPU,MaxRSS,MaxVMSize,Start,End,NodeList` as `results/accounting.txt`. Each stage must finish before interpreting downstream results.
4. Transfer the result files and verify archive SHA-256 digests. The private sparse matrices stay on scratch. For the archived run the job arrays were 3914247 (prepare), 3914279 (tree), 3914345 (extract), 3914383 (linear), 3914384 (pack), 3914497 (conditional) and 3914601 (masked).

## Model and word tables

- `scores.csv` gives each evaluation. `performance.csv` gives the mean of five draws in a decade. A draw is one training sample. All readers use the same calibration and test books, separate from training, in that decade. The test set is the historical v2 test set. V3's additional six-decade reserve is a different evaluation.
- `rankings.csv` gives up to 50 positive words per draw, classifier and POS view. `support.csv` orders by recurrence, median rank when present and mean share. The word map sums positive mass over POS tags before ranking the combined view. For trees only, both directions can contribute to a word's importance. Classifier and POS views have different denominators.
- `design.csv` gives all four cell counts for the conditional design before sampling negatives. Roles 1, 2 and 3 indicate training, calibration and test. A counts both words, B the context only, C democracy only and D neither. `conditional.csv` and `masked.csv` include actual training and assessment counts. `context_words.csv` and `masked_words.csv` give up to 30 terms per list, including signed adjustments for the interaction model.
- `accounting.csv` sums CPU seconds before dividing by elapsed time times allocated CPUs. Job steps are excluded to avoid double counting. It excludes the separate 13-term cache sync.

## Conditional design

Only the six v3 feasibility decades and the pooled v2 training records enter this experiment. All volumes attached to a bibliographic key share their role. We reused the first of the 100 feasibility assignments. It met the count thresholds in 59 of 60 cases. A condition is an exact case-insensitive body token under any POS. The label is the noun democracy. We count presence of alphabetic noun, verb and adjective spellings at least two characters long. We omit the target and the chosen condition. Other related words can remain. A page with no retained predictor still receives an intercept score.

For each context, keep all joint training pages. Randomly thin the much larger context-only pool at rate min(1, 4A/B), then retain up to three negatives per positive. The background pool contains all training positives and an independent 8% sample of training negatives. After excluding pages mentioning the chosen term, draw equal numbers of positives and negatives to those in the context arm, without replacement within each class. The arms match on page counts by class. Their book or genre composition can differ. The same page can enter several term experiments.

The vocabulary comes from both training arms combined, capped at 10,000 spellings by page frequency and requiring five occurrences. Fit four binomial elastic nets with alpha 0.1, binary inputs without standardisation and up to 28 penalties. Fit one separately on each arm. Pool both arms with an unpenalised term indicator for shared slopes, then allow additional term-by-word interactions with double penalty. For each model, select the penalty by average precision on the same held-out context-positive calibration pages. Here context-positive means the conditioning word is present regardless of the democracy label. Thus the model trained on the other arm also gets context-specific penalty selection.

Evaluate all four methods on every eligible test page with the condition. The displayed quantity is average precision on raw scores, with tied scores grouped. Within a case, all contrasts use identical test pages. Resample the test bibliographic records with replacement 250 times, sharing bootstrap weights across models. Percentile intervals describe test-record variability conditional on these fits. They omit training, model selection and multiple-comparison uncertainty. We cannot infer causal effects of adding a word to a page.
