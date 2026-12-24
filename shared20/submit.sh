#!/bin/bash
set -euo pipefail
umask 077
stage=$1
read -r name cores limit gib minutes partition < <(awk -v s="$stage" '$1==s' shared20/resources.tsv)
test "$name" = "$stage"
args=()
if [[ "$stage" != design ]]; then
  args+=(--array="$2%${LIMIT:-$limit}")
fi
if [[ -n ${3:-} ]]; then args+=(--dependency="afterok:$3" --kill-on-invalid-dep=yes); fi
job=$(sbatch --parsable -p "$partition" -c "$cores" --mem="${GIB:-$gib}G" -t "$minutes" -J "s20-$stage" -o logs/%x-%A_%a.log "${args[@]}" shared20/job.sh "$stage")
echo "$stage ${2:-none} $job" | tee -a state/jobs
