#!/bin/bash
#SBATCH --job-name=dem-fit
#SBATCH --partition=parallel
#SBATCH --time=01:00:00
#SBATCH --cpus-per-task=2
#SBATCH --mem=32G
#SBATCH --array=0-14%8
#SBATCH --output=logs/fit-%A_%a.log
set -euo pipefail
umask 077
export OPENBLAS_NUM_THREADS=1 OMP_NUM_THREADS=1 MKL_NUM_THREADS=1
ulimit -v
exec "${DEMAGOGUES_SINGULARITY:-/usr/bin/apptainer}" exec --bind /nfs/scratch \
  "${DEMAGOGUES_SIF:-/nfs/scratch/$USER/containers/demagogues.sif}" Rscript --vanilla pilot/fit.R "$SLURM_ARRAY_TASK_ID" "$@"
