# Reproduce the December 2026 pilot

See [the findings](../PILOT.md). Work from the project root. The aggregate figure needs only base R and the transfer CSV.

```powershell
Rscript pilot/plot.R
```

## Audit the local results

Private files are in `exports/pilot-20261220/` outside Git. The two archives were extracted there. The first holds the per-volume audit, split assignments, fitted readers, version comparisons, logs, checksums and primary tables. The second holds the additional fits and accounting. To recreate the summaries after extraction, run the following with the project library active.

```powershell
Rscript pilot/summarise.R exports/pilot-20261220
Rscript pilot/accounting.R exports/pilot-20261220
Rscript pilot/plot.R exports/pilot-20261220/summary
```

SHA-256 checksums for these local copies follow. See `SHA256SUMS` beside them for the frozen archive and five compressed manifests.

```text
dda4eae6d9280cc1bc603505ddd4b3ac172eb5a15b5ba8449b87c4cb627dc3ae  pilot-results.tar.gz
7695d01464ec153b8c11aca50bb2748b9696e6288ad00e410f9c9328d4181279  followup.tar.gz
a3229f43ac0fe475b5ee8d088d1542afdc979c109c480637b88f6e7d955655fe  LiblineaR_2.50-2.tar.gz
52d58f26942e5438bdda290f6e4236ef80dcb9ef1c9235363d3bebc8a5c0350f  demagogues.sif
```

The SIF remains on the cluster. The production clone used for the inventory was at `8174a5a01ed5e98ac7b488ed38bd7dbc88decced`. The pilot scripts are separate. The SIF reported glmnet 4.1-10, xgboost 3.1.2.1, yardstick 1.3.2, Matrix 1.7-3 and LiblineaR 2.10-24.

## Run from a new private directory on Rāpoi

The original scratch directory is `/nfs/scratch/marquexa/democracy-pilot-20261220`. Leave it intact. Create a new directory under scratch with permissions 700 and copy in `pilot/`, `R/dfm_functions.R`, `R/pilot_validation.R`, the Slurm scripts, and the verified candidate source tarball. Preserve the relative paths. Use the original SIF or set `DEMAGOGUES_SIF` to an equivalent copy. The pilot uses Python 3 standard libraries on the host and R inside Apptainer. No active targets store is needed when using the frozen archive.

Run the following from the new directory. Use the frozen `snapshot/` with its extracted `archive/`, `local.paths.gz`, and uncompressed `*.ids.txt` from the original pilot. Alternatively unpack `worksets.tar` into `snapshot/` and decompress the two ID lists there. Only for a **new** inventory, run `sbatch --wait slurm/preserve.sh` before the draw instead. It reads the production cache, catalogue and store and contacts HTRC. The extraction assumes unchanged original cache paths. Copy the prior `topup/` alongside `snapshot/` if available to allow an offline rerun.

The commands serialize stages for clarity. The original pilot submitted equivalent stage commands directly with some overlap. They use the five periods, 40 shards, 15 tasks and three draws in `pilot/config.yml`. Adjust array sizes if changing that design. The Slurm wrapper below is a convenience for reruns.

```bash
set -eu
umask 077
mkdir logs results
years=1790,1830,1860,1940,1990
stage() {
    local name=$1
    shift
    sbatch --wait -J "dem-$name" "$@" slurm/pilot-stage.sh "$name"
}
stage draw
stage coverage
sbatch --wait slurm/pilot-extract.sh
stage topup
stage matrix --array="$years"
stage version --mem=8G
stage svm --array="$years" --mem=32G
sbatch --wait slurm/pilot-fit.sh
sbatch --wait -J dem-followup -o logs/followup-%A_%a.log slurm/pilot-fit.sh --followup
stage compare --array="$years"
stage splits --array="$years"
# Optional preservation step. Fetch the remaining missing IDs for the full workset.
sbatch --wait slurm/complete-cache.sh
```

For accounting, supply only this run's job IDs. Use Slurm array parents once. The original parent IDs were 3896122,3896123,3896124,3896125,3896145,3896146,3896151,3896152,3896153,3896159,3896161,3896167,3896169,3896179,3896189,3896190 and 3896197. Record failed attempts too.

```bash
sacct -j "$JOB_IDS" -nP -o JobID,JobName,State,ElapsedRaw,AllocCPUS,TotalCPU,MaxRSS,MaxVMSize,ReqMem > results/accounting.txt
tar -czf audit.tar.gz results/*.csv results/draw.tsv results/shard-*.tsv results/topup.tsv \
  results/svm-*.rds results/reader-*.rds results/accounting.txt logs/*.log
sha256sum audit.tar.gz
```

Fetch into a fresh private folder, verify the checksum, extract and use the local summary commands with that folder as the argument. Only publish aggregate tables after review. The `members` and `draw` files contain IDs.
