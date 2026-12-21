# Reproducing the democracy confirmation

See [the report](../CONFIRMATION.md) and [the protocol](protocol.md). The analysis uses the [pilot](../PILOT.md) extraction and weighting conventions. It is separate from the production targets pipeline.

## Local audit

The private directory `exports/confirm-20261220/` contains `confirmation.tar.gz`, SHA-256 `b16070de6ef5b47e251625a79b95ae448145bd48cc5ff4a955b51eadcdaceb02`. This archive includes the draw, per-shard counts, model readers, cluster memberships, metrics, bootstrap AP, logs, Slurm accounting and compute scripts. The page matrices remain on scratch. Run at the project root with the project R library active.

```powershell
$root = 'exports/confirm-20261220'
Rscript confirm/report.R $root
Rscript pilot/accounting.R $root
Rscript confirm/overlap.R $root exports/pilot-20261220
Rscript confirm/plot.R "$root/summary"
```

The first two commands require the extracted confirmation archive. For overlap, extract the democracy workset metadata from the pilot worksets.tar under `$root/archive`. Keep the completed SOLR result files or cached RDS worksets in `$root`. Overlap never issues network requests. The aggregate publication copies live in `data/confirm_20261220/`. The three plots can be regenerated from those alone with `Rscript confirm/plot.R`.

## Repeating the calculations on Rāpoi

Use a new private scratch directory. Keep the source runs `democracy-pilot-20261220` and `democracy-confirm-20261220` unchanged. Link `previous` there to the original pilot directory, which holds the frozen metadata, pilot draw and EF supplement. The production EF cache is read only. Use the pilot SIF identified in [the pilot runbook](../pilot/README.md). Copy the relative paths for `confirm/`, `R/dfm_functions.R`, `R/pilot_validation.R`, `pilot/extract.py`, `pilot/read.R`, `pilot/matrix.py` and `slurm/confirm.sh`.

Use one stage at a time. These examples serialize stages to keep the cap simple. Review the accounting after the initial pairs, inspect logs and verify all shards before the next stage. The first six indices are the probe. The paired array indexes the other 98 shards. Each shard is written once. The script refuses to overwrite completed extraction work. Numbers below assume the frozen design.

```bash
set -eu
umask 077
mkdir logs results
years=1800,1820,1830,1840,1860,1880,1900,1920,1940,1960,1980,1990,2000
stage() {
    local name=$1
    shift
    sbatch --wait -J "dem-$name" "$@" slurm/confirm.sh "$name"
}
stage draw --mem=8G
sha256sum results/draw.tsv
stage extract --array=0,8,32,56,80,96 --mem=4G
stage pairs --array=0-5 --mem=4G
stage pairs --array=6-48%6 --mem=4G
stage matrix --array=0-5 --mem=4G
stage model --array="$years%6" --mem=16G
stage cluster --array="$years%4" --mem=12G
stage transfer --array="$years%2" --mem=12G
```

The original run paired the final two arrays with four and two concurrent jobs respectively. All jobs used two allocated CPUs. The initial probe requested one and the scheduler assigned two. The first transfer checks (1800s, 1990s) used the full PPMI transformation. The optimized version uses all training predictors for each denominator and evaluates the logarithm only for nonzero coefficients. All 26 same-period AP values matched the corresponding model fits within 1e-8.

Original Slurm parent IDs were 3896215, 3896216, 3896217, 3896223, 3896229, 3897930, 3897936, 3898455, 3899453, 3899456, 3899459, 3899461 and 3899466. For a fresh run set JOB_IDS to the new comma-separated list. Include failed jobs in accounting.

```bash
sacct -j "$JOB_IDS" -nP -o JobID,JobName,State,ElapsedRaw,AllocCPUS,TotalCPU,MaxRSS,MaxVMSize,ReqMem > results/accounting.txt
tar -czf confirmation.tar.gz results/*.csv results/*.rds results/draw.tsv results/accounting.txt results/shard*.tsv logs/*.log confirm/*.R confirm/*.py confirm/*.md slurm/confirm.sh
sha256sum confirmation.tar.gz
```

## Workset acquisition

`confirm/workset.R` exports IDs and matching-page counts from the HTRC EF2 SOLR stream through the project's hathiTools query builder. Fetch one date window at a time. With a complete raw response use `raw_path` to validate it offline. A missing EOF, duplicate ID or exception fails validation. Never treat a partial response as a sample. Existing validated worksets are reused. This is separate from the production fallback to Bookworm.

```r
source("confirm/workset.R")
root <- "exports/confirm-20261220"
suffrage <- get_rollup("suffrage", 1830:1839, root)
equality <- get_rollup("equality", 1830:1839, root)
```

Use the raw IDs only after metadata harmonization. The July workset has its own catalogue and language filters. A new SOLR rollup may include multiple editions, serials and volumes with no eligible English pages after filtering.
