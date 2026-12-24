#!/bin/bash
# bash penalty/decades_submit.sh fit|transfer [ARRAY] [JOB_TO_WAIT_FOR]
set -euo pipefail
umask 077
stage=$1
read -r name partition cpus limit gib minutes < <(awk -v s="$stage" '$1==s' penalty/decades_resources.tsv)
test "$name" = "$stage"
args=()
if [[ -n "${3:-}" ]]; then args+=(--dependency=afterok:"$3" --kill-on-invalid-dep=yes); fi
job=$(sbatch --parsable -p "$partition" -c "$cpus" --mem="${gib}G" -t "$minutes" -J "dec-$stage" \
  -o logs/%x-%A_%a.log --array="${2:-0-12}%$limit" "${args[@]}" penalty/decades_job.sh "$stage")
echo "$stage ${2:-0-12} $job" >> state/jobs
echo "$job"
