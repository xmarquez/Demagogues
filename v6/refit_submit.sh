#!/bin/bash
# bash v6/refit_submit.sh [ARRAY]. Without ARRAY, all 45 tasks (two training draws each).
# Finished draws are skipped, so rerunning after a failure is safe once the job has ended.
set -euo pipefail
umask 077
read -r name partition cpus tasks limit gib minutes < <(awk '$1=="refit"' v6/refit_resources.tsv)
test "$name" = refit
array=${1:-0-$((tasks-1))}
job=$(sbatch --parsable -p "$partition" -c "$cpus" --mem="${gib}G" -t "$minutes" -J v6-refit \
  -o logs/%x-%A_%a.log --array="$array%$limit" v6/refit_job.sh)
echo "refit $array $job" | tee -a state/jobs
