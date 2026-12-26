#!/bin/bash
# bash diversity/submit.sh STAGE YEAR. Finished fits are skipped, so a failed job can be resubmitted.
set -euo pipefail
umask 077
read -r name partition cpus gib minutes < <(awk -v s="$1" '$1==s' diversity/resources.tsv)
test "$name" = "$1"
job=$(sbatch --parsable -p "$partition" -c "$cpus" --mem="${gib}G" -t "$minutes" -J "div-$1" -o logs/%x-%j.log \
  diversity/job.sh "$1" "$2")
echo "$1 $2 $job" | tee -a state/jobs
