#!/bin/bash
set -euo pipefail
umask 077
view=$1
stage=$2
[[ "$view" = complete || "$view" = recovered ]]
read -r name cores limit gib minutes partition < <(awk -v s="$stage" '$1==s' shared20/resources.tsv)
test "$name" = "$stage"
opts=()
if [[ -n ${4:-} ]]; then opts+=(--dependency="afterok:$4" --kill-on-invalid-dep=yes); fi
job=$(sbatch --parsable --chdir="$PWD/$view" -p "$partition" -c "$cores" --mem="${GIB:-$gib}G" -t "$minutes" -J "s20-$stage" -o "$PWD/logs/%x-%A_%a.log" --array="$3%${LIMIT:-$limit}" "${opts[@]}" shared20/job_view.sh "$stage")
echo "$stage $3 $job" | tee -a state/jobs
