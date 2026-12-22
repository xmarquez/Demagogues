#!/bin/bash
# Stages: order PER_DECADE | rest | extra [serials] | sync STREAMS [LIMIT] | scan SHARDS [TOP] (two shards per array task)
set -euo pipefail
umask 077
export PYTHONPATH="$PWD/authority:$PWD/worksets" PYTHONDONTWRITEBYTECODE=1
stage=$1
shift
if [[ $stage = scan ]]; then
  python3 -u authority/scan.py $((2 * SLURM_ARRAY_TASK_ID)) "$@" &
  pid=$!
  python3 -u authority/scan.py $((2 * SLURM_ARRAY_TASK_ID + 1)) "$@"
  wait "$pid"
else
  exec python3 -u "authority/$stage.py" "$@"
fi
