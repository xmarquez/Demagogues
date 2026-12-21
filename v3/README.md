# Reproducing the six-decade studies

[Results](../DEMOCRACY_V3.md) · [Context vocabulary](terms.csv)

Run scripts from the project root. This is a standalone experiment on the frozen [v2 design](../v2/README.md). It uses no active targets store or live SOLR calls. All identifiers, fitted weights, scratch data and Slurm logs stay in private directories. The archived Rāpoi run is in `/nfs/scratch/marquexa/democracy-v3-20261220`. Its local checkpoints are in `exports/v3-20261220`.

## Rebuild the local outputs

With the archived files present and project libraries active, use the following commands. The census and model analyses can be rebuilt independently. The final command generates a standalone, local HTML file.

```powershell
Rscript v3/select.R screenS screenX
Rscript v3/census.R
Rscript v3/report.R
Rscript v3/accounting.R
Rscript v3/test.R
Rscript v3/view.R
```

The script `select.R` sees screening scores only. Each screen uses the first 500 volumes of the first draw, a 10,000-feature vocabulary, the original calibration books and equal weight per decade. It retains one configuration for each SVM penalty and the best alternative to the original XGBoost settings. The SVM screen crosses two penalties, five costs, two balancing choices and four transformations. The XGBoost screen uses 120 rounds and patience 15. All full evaluations use a 30,000-feature training vocabulary except for the Bayes grid, which tests four sizes from 5,000 to 60,000. Per-draw choices use only calibration scores. XGBoost selects the round by calibration PR AUC. AP ranks the screened configurations. Calibration books also set thresholds and logistic probability mappings.

`cells.csv` gives four cells in the order both words, context alone, democracy alone, neither. Each cell reports pages, volumes and distinct bibliographic records. `within_volume_AB` counts volumes with context pages both with and without democracy. `within_volume_AC` counts volumes with democracy pages both with and without the context. Effective records equal the inverse sum of squared record shares of joint pages. The pooled training sample deduplicates volumes appearing in several draws. In `feasibility.csv`, repeat means all five draws and both v2 assessment splits passed the thresholds. Expand means pooled training passed but at least one assessment split fell short. Sparse means the training pool fell short. The separate `splits_passed` column uses only records in the training pool.

## New cluster runs

Use a fresh private workspace for any rerun and a separate local output directory for any new design. Keep the archived inputs unchanged. On the project machine, `v3/reserve.R` reconstructs the reserve from the July metadata after excluding v2, pilot and confirmation keys. `v3/schedule.R` generates two Bash files from `democracy_v3_resources()` in `cluster_resources.R`.

1. Stage the `v3` scripts and terms, the generated `screen.sh`, `assess.sh` and `reserve.tsv` under the new root. Link `frozen` to the v2 Rāpoi directory and `lib-candidate` to the pilot library containing LiblineaR 2.50-2. The other environment requirements are the host EF cache and the preserved Apptainer image. The shell scripts use LF line endings.
2. Run `bash screen.sh`. Monitor all arrays, including the independent census. The census uses 24 shards per decade. The fresh extraction covers the new test books only. Preparation constructs 36 private sparse inputs including six smaller screens. Each full fit reuses the sampled v2 negatives and all scorable calibration and new test pages.
3. Transfer `checks/screenS-*.rds`, `checks/screenX-*.rds` and `checks/*.tsv` into the local checkpoint folder preserving `checks/`. Run `v3/select.R screenS screenX` under Rscript and stage the two outputs `winner.txt` and `svm.csv` in the remote `v3/` subdirectory.
4. Run `bash assess.sh`. The revised launcher balances two independent single-threaded tree processes within a two-CPU allocation. The original run used separate `long` and `winner` arrays with one process per two CPUs and an OpenMP limit of one. All output names are unchanged. Record Slurm job IDs and use `sacct -nP -j JOB_IDS -o JobID,JobName,State,ElapsedRaw,AllocCPUS,TotalCPU,MaxRSS,MaxVMSize,Start,End,NodeList` to create `checks/accounting.txt`.
5. Copy back `checks/linear-*.rds`, `checks/long-*.rds`, `checks/winner-*.rds` and accounting. Verify transfer hashes before rebuilding local outputs. The full sparse input matrices stay on scratch. A new test of revised model choices needs a new assessment sample.

## Archived transfer hashes

The local archives below were checked against SHA-256 digests from the cluster. Use the final SVM screen archive. The earlier partial snapshot lacked one array element.

```text
5a5a5ea5700a2169156c12fa26514c1fddbbf57965f4b54b5e1dbf0ff116e0a7  first.tar.gz
0f9b1dee372f9318ae192c1be408aa9d605075dc7fe9f375022f938441117c53  svm-final.tar.gz
bf9aca07ca77f6dd4dec34cc1f7465e347099cb80da8e6500dcb9d3585943597  linear.tar.gz
4ff1caa8f0b817b891be710297e112022d9c54566ee6224cf0dd7ec20988a22c  final.tar.gz
```
