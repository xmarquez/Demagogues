#!/bin/bash
# Copy the finished fits and the frozen design from Rapoi into exports/authority-20261223 (private, ignored by git).
# Usage, in Git Bash from the project root: bash authority/fetch.sh marquexa@raapoi.vuw.ac.nz
set -euo pipefail
host=$1
remote=/nfs/scratch/marquexa/authority-readers-20261223
to=exports/authority-20261223
mkdir -p "$to"
ssh -n "$host" "cd $remote && test ! -e results.tar.gz && tar -czf results.tar.gz design/authorit* design/coverage.tsv state/jobs \
    results/authorit*/*.rds && sha256sum results.tar.gz > results.sha256 || test -s results.sha256"
scp -q "$host:$remote/results.tar.gz" "$host:$remote/results.sha256" "$to/"
cd "$to"
sha256sum -c results.sha256
tar -xkzf results.tar.gz
ls results/*/*.rds | wc -l
