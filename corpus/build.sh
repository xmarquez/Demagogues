#!/bin/bash
# Queue the full index. Run from the scratch run folder: AFTER='afterok:JOB?afterok:RETRY' bash corpus/build.sh RUN
# Uses a frozen copy of the scripts, so later edits can't affect waiting jobs. Each stage waits for the one before it.
# Reading and sorting each have a second pass that only redoes unfinished pieces, with more memory.
set -euo pipefail
run=$1
export CODE=code-$run
[ ! -e "$CODE" ] && [ -s "$run/list.parquet" ] || { echo "Needs a finished list and a new run name"; exit 1; }
cp -r corpus "$CODE"
PARTS=512
queue() { local job; job=$(sbatch --parsable --nice=500 "$@"); echo "$job $run $*" >> state/jobs; echo "$job"; }
cuts=$(queue -J ix-cuts ${AFTER:+-d "$AFTER"} -c 1 --mem=8G -t 120 "$CODE/job.sh" index.py stretches "$run" 512 2000)
read=$(EACH=2 queue -J ix-read -d afterok:$cuts --array=0-255%64 -c 1 --mem=6G -t 600 "$CODE/array.sh" read "$run" $PARTS)
read2=$(EACH=16 queue -J ix-read2 -d afterany:$read --array=0-31 -c 1 --mem=16G -t 1440 "$CODE/array.sh" read "$run" $PARTS)
sort=$(EACH=4 DUCKDB_MEMORY=24GB queue -J ix-sort -d afterok:$read2 --array=0-127%8 -c 8 --mem=32G -t 240 "$CODE/array.sh" sort "$run" $PARTS)
sort2=$(EACH=32 DUCKDB_MEMORY=48GB queue -J ix-sort2 -d afterany:$sort --array=0-15%4 -c 8 --mem=64G -t 600 "$CODE/array.sh" sort "$run" $PARTS)
finish=$(DUCKDB_MEMORY=16GB queue -J ix-finish -d afterok:$sort2 -c 4 --mem=24G -t 120 "$CODE/job.sh" index.py finish "$run")
check=$(DUCKDB_MEMORY=20GB queue -J ix-check -d afterok:$finish -c 8 --mem=40G -t 240 "$CODE/job.sh" check.py "$run" 200 12)
echo "cuts $cuts read $read read2 $read2 sort $sort sort2 $sort2 finish $finish check $check"
