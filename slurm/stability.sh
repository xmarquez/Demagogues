#!/bin/bash
#SBATCH --partition=parallel
#SBATCH --cpus-per-task=2
#SBATCH --time=00:25:00
#SBATCH --mem=4G
#SBATCH --output=logs/%x-%A_%a.log
set -euo pipefail
umask 077
export OMP_NUM_THREADS=1 OPENBLAS_NUM_THREADS=1 MKL_NUM_THREADS=1
export APPTAINERENV_OMP_NUM_THREADS=1 APPTAINERENV_OPENBLAS_NUM_THREADS=1 APPTAINERENV_MKL_NUM_THREADS=1
id=$SLURM_ARRAY_TASK_ID
years=(1860 1940 1990)
case "$1" in
  extract)
    python3 -B -m stability.extract "$((id*2))" &
    pid=$!
    python3 -B -m stability.extract "$((id*2+1))"
    wait "$pid" ;;
  matrix)
    test "$(find results -name 'shard-*.tsv' | wc -l)" = 48
    python3 -B pilot/matrix.py 1990 16 &
    pid=$!
    python3 -B pilot/matrix.py 1860 16
    python3 -B pilot/matrix.py 1940 16
    wait "$pid" ;;
  compare|fit|disjoint)
    exec /usr/bin/apptainer exec --bind /nfs/scratch "/nfs/scratch/$USER/containers/demagogues.sif" \
      Rscript --vanilla stability/fit.R "$1" "$id" ;;
  *) exit 2 ;;
esac
