#!/bin/bash
#SBATCH --job-name=ht-worksets
#SBATCH --partition=parallel
#SBATCH --time=9-00:00:00
#SBATCH --cpus-per-task=2
#SBATCH --mem=8G
#SBATCH --output=logs/worksets-%j.log
set -euo pipefail
umask 077
test -s state/july.ids
test -e state/checked
test -d cache
test -e prior/snapshot/2020.03.file_listing.txt
export PYTHONDONTWRITEBYTECODE=1
date -u
df -h .
exec python3 -u worksets/sync.py
