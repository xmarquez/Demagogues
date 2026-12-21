#!/bin/bash
#SBATCH --partition=parallel
#SBATCH --cpus-per-task=2
#SBATCH --time=00:25:00
#SBATCH --mem=3G
#SBATCH --output=logs/%x-%A_%a.log
# Issue one stage at a time. See confirm/README.md for arrays and memory overrides.
set -euo pipefail
umask 077
export OMP_NUM_THREADS=1 OPENBLAS_NUM_THREADS=1 MKL_NUM_THREADS=1
export APPTAINERENV_OMP_NUM_THREADS=1 APPTAINERENV_OPENBLAS_NUM_THREADS=1 APPTAINERENV_MKL_NUM_THREADS=1
id=${SLURM_ARRAY_TASK_ID:-0}
case "$1" in
  pairs)
    # Rāpoi allocates both hardware threads even when one CPU was requested.
    todo=()
    for ((i=0;i<104;i++)); do
      case $i in 0|8|32|56|80|96) continue ;; esac
      todo+=("$i")
    done
    python3 -B -m confirm.extract "${todo[2*id]}" &
    pid=$!
    python3 -B -m confirm.extract "${todo[2*id+1]}"
    wait "$pid" ;;
  extract) exec python3 -B -m confirm.extract "$id" ;;
  matrix)
    periods=(1800 1820 1830 1840 1860 1880 1900 1920 1940 1960 1980 1990 2000)
    done_count=$(find results -name 'shard-*.tsv' | wc -l)
    test "$done_count" = 104
    if (( id == 0 )); then
      python3 -B pilot/matrix.py 1820 8 &
      pid=$!
      python3 -B pilot/matrix.py 1800 8
      python3 -B pilot/matrix.py 1830 8
    else
      python3 -B pilot/matrix.py "${periods[2*id+1]}" 8 &
      pid=$!
      python3 -B pilot/matrix.py "${periods[2*id+2]}" 8
    fi
    wait "$pid" ;;
  draw|model|cluster|transfer)
    ulimit -v
    exec /usr/bin/apptainer exec --bind /nfs/scratch \
      "${DEMAGOGUES_SIF:-/nfs/scratch/$USER/containers/demagogues.sif}" Rscript --vanilla "confirm/$1.R" "$id" ;;
  *) exit 2 ;;
esac
