#!/bin/bash
set -euo pipefail
umask 077
export OMP_NUM_THREADS=1 OPENBLAS_NUM_THREADS=1 MKL_NUM_THREADS=1
export APPTAINERENV_OMP_NUM_THREADS=1 APPTAINERENV_OPENBLAS_NUM_THREADS=1 APPTAINERENV_MKL_NUM_THREADS=1
exec /usr/bin/apptainer exec --bind /nfs/scratch "/nfs/scratch/$USER/containers/demagogues.sif" \
  Rscript --vanilla penalty/decades.R "$1" "$SLURM_ARRAY_TASK_ID"
