#!/bin/bash
#SBATCH --job-name=dem-cache
#SBATCH --partition=parallel
#SBATCH --time=01:00:00
#SBATCH --cpus-per-task=2
#SBATCH --mem=4G
#SBATCH --output=logs/cache-%j.log
# Stage only the missing July IDs, alongside the original cache.
set -euo pipefail
umask 077
mkdir -p topup
python3 - <<'PY'
import os
with open("results/missing-cache.txt") as ids, open("results/missing.paths", "w") as paths:
    for raw in ids:
        ns, code = raw.strip().split(".", 1)
        key = code.translate(str.maketrans(":/.", "+=,"))
        print(ns + "/" + key[::3] + "/" + ns + "." + key + ".json.bz2", file=paths)
PY
# Guard against accidentally requesting an entire release.
test "$(wc -l < results/missing.paths)" -le 5000
rsync -a --ignore-existing --contimeout=30 --timeout=180 --files-from=results/missing.paths \
  data.analytics.hathitrust.org::features-2020.03/ topup/
(cd topup && xargs -d '\n' -a ../results/missing.paths sha256sum --) > results/topup.sha256
wc -l results/topup.sha256
