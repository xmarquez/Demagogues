#!/bin/bash
# Run from the scratch run folder: bash authority/submit.sh STAGE ARGS...
# Set AFTER=JOBID to wait for another job to end (HOW=afterok or afternotok to depend on the result), and TASKS=0-3 to choose array tasks (scan only).
set -euo pipefail
umask 077
stage=$1
read -r name partition cpus gib minutes limit < <(awk -v s="$stage" '$1==s' authority/resources.tsv)
test "$name" = "$stage"
args=()
if [[ $stage = scan ]]; then args+=(--array="${TASKS:-0-$(($2 / 2 - 1))}%$limit" -o "logs/%x-%A_%a.log")
else args+=(-o "logs/%x-%j.log"); fi
if [[ -n ${AFTER:-} ]]; then args+=(--dependency="${HOW:-afterany}:$AFTER" --kill-on-invalid-dep=yes); fi
id=$(sbatch --parsable -p "$partition" -c "$cpus" --mem="${gib}G" -t "$minutes" -J "au-$stage" "${args[@]}" authority/job.sh "$@")
echo "$(date -u +%FT%TZ) $id $*" | tee -a state/jobs
