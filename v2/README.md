# Reproducing democracy_v2

[Results](../DEMOCRACY_V2.md) · [Open the offline explorer](../data/v2_20261220/explorer.html) · [Design settings](../config/runs/democracy_v2.yml)

This run uses the July 2026 metadata, the original English democracy workset and the March 2020 EF cache. The 13-term download is independent. The experiment does not require a live Solr service. It uses the preserved Rāpoi image at `/nfs/scratch/marquexa/containers/demagogues.sif`. The model environment reported glmnet 4.1-10, XGBoost 3.1.2.1, targets 1.11.4 and yardstick 1.3.2. The original lockfile and image were retained.

## How the pipeline fits together

1. On Windows, `Rscript v2/local.R prepare` builds a design store under `exports/v2-20261220` using `v2/prepare.R`. It reads the frozen workset metadata from `exports/confirm-20261220/archive` and the two TSVs from `exports/stability-20261220`. The [earlier runbook](../stability/README.md) describes the preserved inputs. The 32 design files of each type, the plan and the extraction task index are private. One volume is sampled per bibliographic record within each draw. Some records contribute different volumes to different draws.
2. On Rāpoi, the host-side Python preprocessor reads each selected EF volume once across the five draws. It checks embedded IDs and writes page counts and sharded, compressed features. Use a fresh directory if any extraction code or input changes. The three anchor periods reuse the previous sparse matrices and audits. The remaining 29 use the same Python matrix builder. A final marker records each completed matrix. No network retrieval is attempted by the analysis.
3. Set `TARGET_RUN=democracy_v2` in the V2 environment. The project entry point `_targets.R` loads `v2/pipeline.R` before any legacy grids. A separate store for each period or control allows concurrent Slurm arrays with no shared writer. This graph has 80 targets for the archived design. It requires a staged run directory. The ordinary `full_democracy` graph and its store remain available. Do not point a v2 run at an existing production store.
4. On Windows, `Rscript v2/local.R publish` loads the saved fits, validates the three anchor periods against the stability study and builds the aggregate tables and HTML using a separate reporting store. This step writes only local files. It does not publish a website to a server.

## Cluster reproduction

The December run directory is `/nfs/scratch/marquexa/democracy-v2-20261220`. Keep this directory intact. For a new run, generate the submission file locally with `Rscript v2/schedule.R`, then stage the following under a new private scratch directory, keeping relative paths. Use the same image, cache and original stability run.

- Copy `exports/v2-20261220/design` to `design` and `exports/v2-20261220/submit.sh` to `submit.sh`.
- Copy `_targets.R`, `config/runs/democracy_v2.yml`, `slurm/v2.sh`, the `v2/` scripts, `pilot/extract.py`, `pilot/matrix.py`, `pilot/read.R`, `R/dfm_functions.R`, `R/pilot_validation.R` and `R/coefficient_stability.R`.
- Link `anchor` to the frozen `democracy-stability-20261220` directory. Set `EF_CACHE` if the EF root differs from `/nfs/scratch/$USER/hathi-ef`. All selected files must already exist there.
- From the new staged directory run `bash submit.sh`. This dedicated script is separate from the general crew launcher. It submits an extraction array, paired matrix tasks, per-decade model targets and disjoint-reference targets. The generator uses `democracy_v2_resources()` in `cluster_resources.R`. The default limit is 28 concurrent two-CPU extraction tasks. Set `V2_CONCURRENT` before generation to change this. The archived run used staged probes, then 28, 56 and 76 concurrent extraction tasks as capacity and utilisation permitted. The generated schedule uses a single extraction barrier and uniform resources for easier reproduction.
- Review Slurm job states and extraction logs. A slow shard can be restarted after its previous task ends. The completion stamp identifies the input table and extraction code. To retry a failed model, resubmit the corresponding array element using `slurm/v2.sh run` or `slurm/v2.sh control`. Keep the original input path and store. Failed jobs must be resolved before aggregation.

## Local results

Copy `results/period-*.rds` and `results/control-*.rds` into `exports/v2-20261220/results`. Leave private records and page matrices out of the publication directory. The reference study provides the three disjoint anchors from `data/stability_20261220/pairs.csv` plus validation scores in `fits.csv`. On the archived local machine the model RDS files are already present. The publication command requires all 32 periods and all 14 new controls. For accounting, use `sacct -nP -j JOB_IDS -o JobID,JobName,State,ElapsedRaw,AllocCPUS,TotalCPU,MaxRSS,MaxVMSize,Start,End,NodeList` and save to `exports/v2-20261220/accounting.txt`, then run `Rscript v2/accounting.R`.

- `metrics.csv` contains individual evaluations. Filter to `primary` to remove smaller matched fits. `mask=TRUE` excludes predictors beginning with democra. The cutoff for naïve Bayes is on log odds. Other cutoffs are on model probabilities.
- `performance.csv` averages five training draws, each evaluated on the same held-out books for its decade. `coverage.csv` counts the union of selected volumes, including those without a scorable page. Use the contributing counts in the metrics table for realised training sizes.
- `rankings.csv` and `support.csv` track the top 50 positive coefficients by word after combining POS tags. The support table's mass is averaged over five draws, with unlisted draws contributing zero. Tree models contribute test scores only.
- `adjacent.csv` uses matched training caps. `disjoint.csv` contains five reference pairs per eligible decade. The excess columns subtract the mean of the two endpoints' within-decade divergences. These are descriptive comparisons with shared training pools and fixed calibration sets.

The reporting and design scripts are separate from manuscript rendering. Rāpoi scratch is temporary. The local checkpoints include fitted linear weights and summaries. The large EF cache, matrix files and remote targets stores remain on scratch.
