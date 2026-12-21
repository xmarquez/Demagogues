#!/bin/bash
#SBATCH --job-name=dem-extract
#SBATCH --partition=parallel
#SBATCH --time=01:00:00
#SBATCH --cpus-per-task=2
#SBATCH --mem=6G
#SBATCH --array=0-19%10
#SBATCH --output=logs/extract-%A_%a.log
set -euo pipefail
umask 077
first=$((2 * SLURM_ARRAY_TASK_ID))
python3 pilot/extract.py "$first" &
pid=$!
python3 pilot/extract.py "$((first + 1))"
wait "$pid"
