#!/bin/bash
set -euo pipefail
umask 077
export PYTHONPATH="$PWD/source/worksets"
groups=(bcd e f)
exec python3 -Bu v5/reconcile.py "${groups[$SLURM_ARRAY_TASK_ID]}"
