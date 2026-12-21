#!/bin/bash
set -euo pipefail
umask 077
export PYTHONPATH="$PWD:$PWD/source/worksets"
export OMP_NUM_THREADS=1 OPENBLAS_NUM_THREADS=1 MKL_NUM_THREADS=1
export APPTAINERENV_OMP_NUM_THREADS=1 APPTAINERENV_OPENBLAS_NUM_THREADS=1 APPTAINERENV_MKL_NUM_THREADS=1
case "$1" in
 design) exec python3 -Bu v5/design.py "$2" ;;
 extract|pack)
    python3 -Bu v5/extract.py "$1" "$2" "$SLURM_ARRAY_TASK_ID" 0 &
    pid=$!
    python3 -Bu v5/extract.py "$1" "$2" "$SLURM_ARRAY_TASK_ID" 1
    wait "$pid" ;;
 prepare|linear|tree)
    exec /usr/bin/apptainer exec --bind /nfs/scratch "/nfs/scratch/$USER/containers/demagogues.sif" Rscript --vanilla v5/run.R "$1" "$2" "$SLURM_ARRAY_TASK_ID" ;;
 *) exit 1 ;;
esac
