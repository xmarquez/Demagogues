#!/bin/bash
set -euo pipefail
umask 077
if [[ "${1:-}" = submit ]]; then
  read -r name cores limit gib minutes partition < <(awk '$1=="design"' shared20/resources.tsv)
  job=$(sbatch --parsable -p "$partition" -c "$cores" --mem="${gib}G" -t "$minutes" -J s20-sync -o logs/%x-%j.log shared20/recover.sh)
  echo "sync none $job" | tee -a state/jobs
else
  export PYTHONPATH="$PWD:$PWD/old:$PWD/source/worksets"
  exec python3 -Bu shared20/recover.py
fi
