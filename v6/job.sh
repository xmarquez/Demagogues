#!/bin/bash
set -euo pipefail
umask 077
export PYTHONPATH="$PWD:$PWD/old:$PWD/source/worksets"
export OMP_NUM_THREADS=1 OPENBLAS_NUM_THREADS=1 MKL_NUM_THREADS=1
export APPTAINERENV_OMP_NUM_THREADS=1 APPTAINERENV_OPENBLAS_NUM_THREADS=1 APPTAINERENV_MKL_NUM_THREADS=1
case "$1" in
 design) exec python3 -Bu v6/design.py ;;
 extract|pack)
    python3 -Bu v6/pages.py "$1" "$SLURM_ARRAY_TASK_ID" 0 &
    pid=$!
    python3 -Bu v6/pages.py "$1" "$SLURM_ARRAY_TASK_ID" 1
    wait "$pid" ;;
 fit|cluster|pool|sensitivity) exec /usr/bin/apptainer exec --bind /nfs/scratch "/nfs/scratch/$USER/containers/demagogues.sif" Rscript --vanilla "v6/$1.R" "${SLURM_ARRAY_TASK_ID:-0}" ;;
 bundle) exec bash v6/bundle.sh ;;
esac
