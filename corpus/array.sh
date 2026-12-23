#!/bin/bash
# sbatch --array=... corpus/array.sh COMMAND RUN [PARTS]: some pieces of the index for each array task.
# EACH (default 1) is how many pieces a task does, one after another. CODE is the folder of scripts to use.
#SBATCH --partition=parallel
#SBATCH --output=logs/%x-%A_%a.log
set -uo pipefail
umask 077
export PYTHONPATH="$PWD/${CODE:-corpus}:$PWD/worksets" PYTHONDONTWRITEBYTECODE=1
each=${EACH:-1}
failed=0
for ((i = SLURM_ARRAY_TASK_ID * each; i < (SLURM_ARRAY_TASK_ID + 1) * each; i++)); do
    apptainer exec --bind /nfs/scratch corpus.sif python3 -u "${CODE:-corpus}/index.py" "$1" "$2" "$i" ${3:-} || failed=1
done
exit $failed
