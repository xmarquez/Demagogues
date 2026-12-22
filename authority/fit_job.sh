#!/bin/bash
set -euo pipefail
umask 077
export PYTHONPATH="$PWD" PYTHONDONTWRITEBYTECODE=1 OMP_NUM_THREADS=1 OPENBLAS_NUM_THREADS=1 MKL_NUM_THREADS=1
export APPTAINERENV_OMP_NUM_THREADS=1 APPTAINERENV_OPENBLAS_NUM_THREADS=1 APPTAINERENV_MKL_NUM_THREADS=1
case "$1" in
 extract|pack)
    python3 -u authority/pages.py "$1" "$2" "$SLURM_ARRAY_TASK_ID" 0 &
    first=$!
    python3 -u authority/pages.py "$1" "$2" "$SLURM_ARRAY_TASK_ID" 1
    wait "$first" ;;
 *) exec apptainer exec --bind /nfs/scratch "/nfs/scratch/$USER/containers/demagogues.sif" \
        Rscript --vanilla authority/fit.R "$1" "$2" "$SLURM_ARRAY_TASK_ID" ;;
esac
