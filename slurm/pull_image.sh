#!/bin/bash
# Refresh the Singularity image from GHCR (run on Raapoi after a new
# container build, e.g. when renv.lock changes).
#
#   bash slurm/pull_image.sh [tag]     # default tag: latest
set -euo pipefail

TAG="${1:-latest}"
DEMAGOGUES_SIF="${DEMAGOGUES_SIF:-/nfs/scratch/$USER/containers/demagogues.sif}"

mkdir -p "$(dirname "$DEMAGOGUES_SIF")"
# Rāpoi now supplies Apptainer system-wide. The old EasyBuild tree was retired.
SINGULARITY_BIN="${DEMAGOGUES_SINGULARITY:-/usr/bin/apptainer}"
if [ ! -x "$SINGULARITY_BIN" ]; then
  echo "Missing container runtime: $SINGULARITY_BIN. Set DEMAGOGUES_SINGULARITY." >&2
  exit 1
fi
"$SINGULARITY_BIN" pull --force "$DEMAGOGUES_SIF" "docker://ghcr.io/xmarquez/demagogues:$TAG"
echo "Pulled ghcr.io/xmarquez/demagogues:$TAG -> $DEMAGOGUES_SIF"
