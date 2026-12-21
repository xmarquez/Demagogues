#!/bin/bash
set -euo pipefail
umask 077
id=${2:-$SLURM_ARRAY_TASK_ID}
export OMP_NUM_THREADS=1 OPENBLAS_NUM_THREADS=1 MKL_NUM_THREADS=1
export APPTAINERENV_OMP_NUM_THREADS=1 APPTAINERENV_OPENBLAS_NUM_THREADS=1 APPTAINERENV_MKL_NUM_THREADS=1
case "$1" in
 trees)
    # Each full tree path used one core in the original container. Keep two
    # independent searches busy, taking another draw as soon as either exits.
    export V3_TREE_THREADS=1
    test -s v3/winner.txt
    for ((draw=0;draw<5;draw++)); do
      printf 'winner %d\nlong %d\n' "$((5*id+draw))" "$((5*id+draw))"
    done | xargs -n2 -P2 bash v3/job.sh ;;
 census|fresh|matrix)
    export PYTHONPATH="$PWD/frozen"
    python3 -B v3/pages.py "$1" "$id" 0 &
    pid=$!
    python3 -B v3/pages.py "$1" "$id" 1
    wait "$pid" ;;
 *)
    exec /usr/bin/apptainer exec --bind /nfs/scratch "/nfs/scratch/$USER/containers/demagogues.sif" Rscript --vanilla v3/run.R "$1" "$id" ;;
esac
