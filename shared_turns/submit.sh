#!/bin/bash
set -euo pipefail
umask 077
# Reuse the shared20 fit settings exported from cluster_resources.R.
read -r name cores limit gib minutes partition < <(awk '$1=="fit"' resources.tsv)
test "$name" = fit
test "$cores" = 2
[[ "$1" =~ ^[0-9,-]+$ ]]
sha256sum --quiet -c frozen.sha256
job=$(sbatch --parsable -p "$partition" -c "$cores" --mem="${gib}G" -t "$minutes" -J sb-turns -o logs/%x-%A_%a.log --array="$1%$limit" job.sh)
echo "$1 $job" | tee -a jobs
