#!/bin/bash
set -euo pipefail
umask 077
export APPTAINERENV_OMP_NUM_THREADS=1 APPTAINERENV_OPENBLAS_NUM_THREADS=1 APPTAINERENV_MKL_NUM_THREADS=1
exec /usr/bin/apptainer exec --bind /nfs/scratch "/nfs/scratch/$USER/containers/demagogues.sif" Rscript --vanilla fit.R "$SLURM_ARRAY_TASK_ID"
