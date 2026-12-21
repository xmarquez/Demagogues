#!/bin/bash
#SBATCH --partition=parallel
#SBATCH --cpus-per-task=2
#SBATCH --mem=24G
#SBATCH --time=00:30:00
#SBATCH --output=logs/%x-%A_%a.log
# Standalone helper for the December pilot. Submit stages in PILOT.md order.
set -euo pipefail
umask 077
export OPENBLAS_NUM_THREADS=1 OMP_NUM_THREADS=1 MKL_NUM_THREADS=1
runtime=${DEMAGOGUES_SINGULARITY:-/usr/bin/apptainer}
image=${DEMAGOGUES_SIF:-/nfs/scratch/$USER/containers/demagogues.sif}
container=("$runtime" exec --bind /nfs/scratch "$image")
run_r() { "${container[@]}" Rscript --vanilla "$@"; }
case "$1" in
  draw) run_r pilot/sample.R ;;
  coverage) run_r pilot/inventory.R ;;
  topup) python3 pilot/topup.py ;;
  matrix) python3 pilot/matrix.py "$SLURM_ARRAY_TASK_ID" 40 ;;
  version)
    mkdir -p lib-candidate
    file=LiblineaR_2.50-2.tar.gz
    if [[ ! -s $file ]]; then
      url=https://cran.r-project.org/src/contrib
      curl -fsSL --retry 2 "$url/$file" -o "$file" ||
        curl -fsSL --retry 2 "$url/Archive/LiblineaR/$file" -o "$file"
    fi
    echo "a3229f43ac0fe475b5ee8d088d1542afdc979c109c480637b88f6e7d955655fe  $file" | sha256sum -c -
    export MAKEFLAGS=-j2
    "${container[@]}" R CMD INSTALL -l "$PWD/lib-candidate" "$file"
    ;;
  svm)
    run_r pilot/liblinear.R "$SLURM_ARRAY_TASK_ID" baseline &
    pid=$!
    run_r pilot/liblinear.R "$SLURM_ARRAY_TASK_ID" candidate
    wait "$pid"
    ;;
  compare|splits) run_r "pilot/$1.R" "$SLURM_ARRAY_TASK_ID" ;;
  *) echo "Unknown stage $1" >&2; exit 2 ;;
esac
