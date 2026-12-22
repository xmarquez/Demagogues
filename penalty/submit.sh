#!/bin/bash
# bash penalty/submit.sh STUDY [ARRAY]. Without ARRAY, every task in the study.
# Finished fits are skipped, so rerunning after a failure is safe once the job has ended.
set -euo pipefail
umask 077
study=$1
read -r name tasks limit gib minutes < <(awk -v s="$study" '$1==s' penalty/resources.tsv)
test "$name" = "$study"
array=${2:-0-$((tasks-1))}
job=$(sbatch --parsable -p parallel -c 2 --mem="${gib}G" -t "$minutes" -J "pen-$study" \
  -o logs/%x-%A_%a.log --array="$array%$limit" penalty/job.sh "$study")
echo "$study $array $job" | tee -a state/jobs
