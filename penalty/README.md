# Extended-penalty check for v2-v5 and the confirmation study

The elastic nets in v2-v5 try a fixed list of penalties, from strong to weak, and keep the one that scores best on
the calibration books. The best was often the last one tried, so a weaker penalty might have done better. This check
refits those models with 30 more penalties at the weak end (24 more for the conditional models).

The added steps keep the original spacing. The first 35 steps (28 for the conditional models) are therefore the
original search, and each fit gives two answers: the published choice and the choice on the longer path. The report
first confirms that the published choice comes back, then compares the two.

## What is refitted

| Study | Fits | Settings |
|---|---|---|
| `democracy` | 160 saved draws, three fits each | alpha .1 (v4), alpha .5 with and without the *democra-* words (v2) |
| `tuning` | 30 saved v3 draws, three fits each | alpha .1, .5 and .9, scored on the v3 reserve books |
| `concepts` | 320 saved draws | *liberty* and *freedom*, alpha .1 (v5) |
| `control` | 17 decades, ten disjoint samples each | alpha .5, the within-decade yardstick in v2 |
| `context`, `masked` | 59 supported cases each | the four v4 conditional models |

The confirmation study has its own scripts, described [below](#the-confirmation-study).

XGBoost, SVM and Bayes are not refitted. V6 has its own refit in [`v6/refit.R`](../v6/refit.R).

## Run it

The code runs in `/nfs/scratch/marquexa/penalty-check-20261222` on Rapoi. Links named `v2root` to `v5root` point to the
original study folders, which are only read. `state/disjoint.tsv` is a copy of the private file in
`exports/stability-20261220`. From that folder:

```bash
bash penalty/submit.sh democracy        # every task in one study
bash penalty/submit.sh democracy 60     # one task, as a probe
```

Finished fits are skipped, so a study can be resubmitted after a failure. Wait until its earlier job has ended first.
Each task uses two CPUs for two single-threaded fits. `resources.tsv` holds the memory, time and concurrency limits. To change them, edit
`penalty_resources()` in `cluster_resources.R` and run `Rscript penalty/schedule.R`.

Then, from the project root on this computer:

```powershell
./penalty/fetch.ps1
Rscript penalty/report.R
```

`fetch.ps1` copies the fits to `exports/penalty-20261222`, which is private and ignored by git. `report.R` writes
aggregate tables to `data/penalty_20261222`. `Rscript penalty/test.R` checks the method on synthetic data.

## The confirmation study

`decades.R` repeats the 62 fits in [`CONFIRMATION.md`](../CONFIRMATION.md) and the test of how well each decade's model reads
every other decade. It runs in its own folder, `/nfs/scratch/marquexa/transfer-check-20261222`, where the link `confirmroot`
points to the original study. The second stage needs every fit from the first:

```bash
job=$(bash penalty/decades_submit.sh fit)
bash penalty/decades_submit.sh transfer 0-12 "$job"
```

Then, from the project root on this computer:

```powershell
./penalty/decades_fetch.ps1
Rscript penalty/decades_tables.R
```

The fits go to `exports/transfer-20261222`, which is private. The corrected tables go to `data/corrected_20261222/confirm`,
with the names and columns of `data/confirm_20261220` plus the penalty step chosen. The script first rebuilds the published
fits, scores between decades, summaries and intervals from the original penalties, and stops if anything differs. To redraw
`gains.png` and `transfer.png`, put those tables and the original `themes.csv` in one folder and run `confirm/plot.R` on it.

## Corrected tables

`Rscript penalty/tables.R` and `Rscript penalty/v2_tables.R` write `data/corrected_20261222`. The files have the same
names and columns as the published v4 and v5 tables (and v2, in the `v2` subfolder), with the elastic net replaced by
the longer search. Each script first rebuilds the published tables from the original penalties and stops if anything
differs. The reports, the notebook and the website read the corrected tables. The original folders are unchanged.
