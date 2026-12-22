#!/bin/bash
# bash families/submit.sh BATCH MODE...: queue the given modes for the decades in state/BATCH/items. Finished fits are skipped.
# AFTER=JOBID waits for that job to succeed.
set -euo pipefail
batch=$1; shift
n=$(wc -l < "state/$batch/items")
export APPTAINERENV_OMP_NUM_THREADS=1 APPTAINERENV_OPENBLAS_NUM_THREADS=1 APPTAINERENV_MKL_NUM_THREADS=1
for mode in "$@"; do
    read -r _ cpus limit gib minutes < <(awk -v s="${mode%%-*}" '$1==s' families/resources.tsv)
    job=$(sbatch --parsable -p parallel -c "$cpus" --mem="${gib}G" -t "$minutes" -J "fm-$mode" -o logs/%x-%A_%a.log \
        ${AFTER:+--dependency=afterok:$AFTER --kill-on-invalid-dep=yes} --array="0-$(((n * 5 + 1) / 2 - 1))%$limit" --wrap "apptainer exec --bind /nfs/scratch ../containers/demagogues.sif \
        Rscript --vanilla families/fit.R $mode $batch \$SLURM_ARRAY_TASK_ID")
    echo "$batch $mode $job" | tee -a state/jobs
done
