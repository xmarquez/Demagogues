#!/bin/bash
set -euo pipefail
umask 077
stage=$1
read -r name cores parallel memory minutes partition < <(awk -v s="$stage" '$1==s' v6/resources.tsv)
test "$name" = "$stage"
args=()
case "$stage" in
 design|pool|bundle) n=0 ;;
 extract) n=$(($(wc -l < state/tasks.tsv)-1)) ;;
 pack) n=3 ;;
 fit) n=45 ;;
 sensitivity) n=9 ;;
 cluster) n=3 ;;
 *) exit 1 ;;
esac
if ((n>0)); then
  start=${FIRST:-0}
  end=${LAST:-$((n-1))}
  ((start>=0 && start<=end && end<n))
  args+=(--array="$start-$end%$parallel")
fi
if [[ -n ${2:-} ]]; then args+=(--dependency="afterok:$2" --kill-on-invalid-dep=yes); fi
if [[ -n ${CONCEPT_EXCLUDE:-} ]]; then args+=(--exclude="$CONCEPT_EXCLUDE"); fi
job=$(sbatch --parsable -p "$partition" -c "$cores" --mem="${memory}G" -t "$minutes" -J "shared-$stage" -o logs/%x-%A_%a.log "${args[@]}" v6/job.sh "$stage")
echo "$stage $job" >> state/jobs
echo "$job"
