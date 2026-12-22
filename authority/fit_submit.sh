#!/bin/bash
# bash authority/fit_submit.sh BATCH: every stage for the words and decades listed in state/BATCH/items.
# Each stage waits for the one before it. Finished pieces are skipped, so a batch can be repeated after a failure.
set -euo pipefail
batch=$1
n=$(wc -l < "state/$batch/items")
shards=0
while read -r item; do shards=$((shards + $(awk -F'\t' 'NR==2{print $NF}' "design/$item/plan.tsv"))); done < "state/$batch/items"
submit() {
    local stage=$1 tasks=$2 after=${3:-} name cpus limit gib minutes job
    read -r name cpus limit gib minutes < <(awk -v s="$stage" '$1==s' authority/fit_resources.tsv)
    job=$(sbatch --parsable -p parallel -c "$cpus" --mem="${gib}G" -t "$minutes" -J "af-$stage" -o logs/%x-%A_%a.log \
        --array="0-$((tasks - 1))%$limit" ${after:+--dependency=afterok:$after --kill-on-invalid-dep=yes} authority/fit_job.sh "$stage" "$batch")
    echo "$batch $stage $job" | tee -a state/jobs >&2
    echo "$job"
}
e=$(submit extract $(((shards + 1) / 2)))
k=$(submit pack $(((n + 1) / 2)) "$e")
p=$(submit prepare "$n" "$k")
for stage in linear tree linear-family tree-family; do submit "$stage" $(((n * 5 + 1) / 2)) "$p" > /dev/null; done
