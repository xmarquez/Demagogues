#!/bin/bash
# sbatch --array=... corpus/array.sh COMMAND RUN [PARTS]: some pieces of the index for each array task.
# EACH (default 1) is how many pieces a task does, AT_ONCE (default 1) of them at the same time. CODE is the folder of scripts to use.
#SBATCH --partition=parallel
#SBATCH --output=logs/%x-%A_%a.log
set -uo pipefail
umask 077
[ ! -f LANGUAGE ] || export CORPUS_LANGUAGE=$(cat LANGUAGE)
export PYTHONPATH="$PWD/${CODE:-corpus}:$PWD/worksets" PYTHONDONTWRITEBYTECODE=1
each=${EACH:-1}
first=$((SLURM_ARRAY_TASK_ID * each))
# xargs reports failure if any piece fails, and still does the others.
seq "$first" $((first + each - 1)) | xargs -P "${AT_ONCE:-1}" -I PIECE \
    apptainer exec --bind /nfs/scratch corpus.sif python3 -u "${CODE:-corpus}/index.py" "$1" "$2" PIECE ${3:-}
