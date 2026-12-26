#!/bin/bash
# Run from the scratch run folder: sbatch ... breadth/job.sh pages.py ARGS  or  breadth/job.sh run.R ARGS
#SBATCH --partition=parallel
#SBATCH --output=logs/%x-%j.log
set -euo pipefail
umask 077
export OMP_NUM_THREADS=1 OPENBLAS_NUM_THREADS=1 MKL_NUM_THREADS=1 PYTHONDONTWRITEBYTECODE=1 INDEX=index/full
export APPTAINERENV_OMP_NUM_THREADS=1 APPTAINERENV_OPENBLAS_NUM_THREADS=1 APPTAINERENV_MKL_NUM_THREADS=1
export PYTHONPATH="$PWD/index/search:$PWD/index/worksets"
script=$1
shift
case $script in
  *.py) exec apptainer exec --bind /nfs/scratch index/corpus.sif python3 -u "breadth/$script" "$@" ;;
  *) exec apptainer exec --bind /nfs/scratch "/nfs/scratch/$USER/containers/demagogues.sif" Rscript --vanilla "breadth/$script" "$@" ;;
esac
