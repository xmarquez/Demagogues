#!/bin/bash
set -euo pipefail
umask 077
id=$SLURM_ARRAY_TASK_ID
export OMP_NUM_THREADS=1 OPENBLAS_NUM_THREADS=1 MKL_NUM_THREADS=1
export APPTAINERENV_OMP_NUM_THREADS=1 APPTAINERENV_OPENBLAS_NUM_THREADS=1 APPTAINERENV_MKL_NUM_THREADS=1
case "$1" in
 extract|pack)
    export PYTHONPATH="$PWD/frozen"
    python3 -B v4/context.py "$1" "$id" 0 &
    pid=$!
    python3 -B v4/context.py "$1" "$id" 1
    wait "$pid" ;;
 *)
    exec /usr/bin/apptainer exec --bind /nfs/scratch "/nfs/scratch/$USER/containers/demagogues.sif" Rscript --vanilla v4/run.R "$1" "$id" ;;
esac
