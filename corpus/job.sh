#!/bin/bash
# Run from the scratch run folder: sbatch corpus/job.sh SCRIPT ARGS...
#SBATCH --partition=parallel
#SBATCH --output=logs/%x-%j.log
set -euo pipefail
umask 077
[ ! -f LANGUAGE ] || export CORPUS_LANGUAGE=$(cat LANGUAGE)
export PYTHONPATH="$PWD/${CODE:-corpus}:$PWD/worksets" PYTHONDONTWRITEBYTECODE=1
script=$1
shift
exec apptainer exec --bind /nfs/scratch corpus.sif python3 -u "${CODE:-corpus}/$script" "$@"
