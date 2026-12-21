#!/bin/bash
# Resource options are supplied at submission. Each fit has its own store.
set -euo pipefail
umask 077
id=$SLURM_ARRAY_TASK_ID
export OMP_NUM_THREADS=1 OPENBLAS_NUM_THREADS=1 MKL_NUM_THREADS=1
export APPTAINERENV_OMP_NUM_THREADS=1 APPTAINERENV_OPENBLAS_NUM_THREADS=1 APPTAINERENV_MKL_NUM_THREADS=1
case "$1" in
  extract)
    python3 -B -m v2.extract "$id" 0 &
    pid=$!
    python3 -B -m v2.extract "$id" 1
    wait "$pid" ;;
  run|control)
    export APPTAINERENV_TARGET_RUN=democracy_v2
    exec /usr/bin/apptainer exec --bind /nfs/scratch "${DEMAGOGUES_SIF:-/nfs/scratch/$USER/containers/demagogues.sif}" \
      Rscript --vanilla v2/run.R "$1" "$id" ;;
  *) exit 2 ;;
esac
