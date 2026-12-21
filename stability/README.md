# Democracy sample-size and coefficient study

See the [design and overlap check](protocol.md) and [study report](../STABILITY.md). This is a separate cache-only analysis. It leaves the production targets store, manuscript and confirmation results alone. The private run directory is `/nfs/scratch/marquexa/democracy-stability-20261220`.

## Reproduce the draws

Use the archived pilot and confirmation draws and the July metadata described in [the earlier runbook](../confirm/README.md). Run from the project root with the project library active. The first script expects a clean `exports/stability-20261220` directory and refuses to replace existing draws.

```powershell
Rscript stability/draw.R
Rscript stability/disjoint.R
```

Check all three hashes in the protocol. In a fresh private Rāpoi working directory create `logs`, `results` and `stability`. Link `original` to the frozen `democracy-confirm-20261220` directory and link `confirm`, `pilot`, `previous` and `R` to their counterparts under `original`. Upload the three TSVs to `results/`, and `slurm/stability.sh`, `stability/extract.py` and `stability/fit.R` to `stability/`. The comparison reads the archive's untrimmed matrices. The extraction uses the pre-existing EF cache and July supplement. It will stop on a missing volume.

## Compute

These are the job arrays used on the cluster. The example serializes stages for clarity. The comparison and extraction probes can run concurrently. The two final arrays can run concurrently once all matrices are ready. Check logs and accounting after the probes. Each task uses two CPUs. The matrix task builds all three files.

```bash
set -eu
umask 077
sbatch --wait -J ds-compare --mem=12G --array=1840,1860,1880,1900,1920,1940,1960,1980,1990,2000%2 stability/stability.sh compare
sbatch --wait -J ds-probe --array=0,8,16 stability/stability.sh extract
sbatch --wait -J ds-books --array=1-7,9-15,17-23%5 stability/stability.sh extract
sbatch --wait -J ds-matrix --array=0 stability/stability.sh matrix
sbatch --wait -J ds-fit --mem=24G --array=1860,1940,1990 stability/stability.sh fit
sbatch --wait -J ds-split --mem=24G --array=1860,1940,1990 stability/stability.sh disjoint
```

The original jobs used IDs 3899507, 3899504, 3899514, 3901344, 3901345 and 3901385 respectively. Use `sacct -nP -j JOB_IDS -o JobID,JobName,State,ElapsedRaw,AllocCPUS,TotalCPU,MaxRSS,MaxVMSize,ReqMem` for accounting, including batch steps.

## Local checks

The verified local archive `exports/stability-20261220/results/study.tar.gz` has SHA-256 `dade7189ee61019cff5eb1108dbed6a54fb7ef8a9fd5a4013cede7472f055b62`. It contains relative paths starting with `results/`, `logs/` and `stability/`. To recover in a new directory, extract there, keeping the extracted draw TSVs in `results/` and copying the three draw TSVs one level above it for the reporting scripts.

Place the job CSVs and coefficient RDS files under `exports/stability-20261220/results/` alongside `accounting.txt`. Keep the three draw TSV files one directory above that. Create `data/stability_20261220/` for aggregate outputs. The plotting script also runs directly on those aggregate files. The full model coefficients, HTIDs, logs and bootstrap replicates remain private.

```powershell
Rscript stability/compare.R
Rscript stability/report.R
Rscript stability/plot.R
Rscript pilot/accounting.R exports/stability-20261220
Copy-Item exports/stability-20261220/summary/accounting.csv data/stability_20261220/
```

Each fit appears twice in `fits.csv`, once for word probabilities and once for separate word/POS probabilities. Filter on `unit` before counting. The coefficient vectors include every nonzero coefficient, with negative coefficients excluded only when computing positive mass. For each pair the missing terms have zero mass in the union, and an unlisted top-50 word is tied at rank 51. The support table counts membership in a top-50 list across five draws. Its mean mass is conditional on being listed.
