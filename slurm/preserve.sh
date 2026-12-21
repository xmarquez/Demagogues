#!/bin/bash
#SBATCH --job-name=dem-preserve
#SBATCH --partition=parallel
#SBATCH --time=03:00:00
#SBATCH --cpus-per-task=2
#SBATCH --mem=4G
#SBATCH --output=logs/preserve-%j.log
# Run from a new private pilot directory, with the July store mounted read-only by convention.
set -euo pipefail
umask 077
root=${SCRATCH_ROOT:-/nfs/scratch/$USER}
source_tree="$root/Demagogues"
out="$PWD/snapshot"
mkdir -p "$out"
cd "$out"
# Do not mix releases or overwrite an existing snapshot.
mkdir archive
git -C "$source_tree" rev-parse HEAD > archive/source-commit
date -u > archive/started
cp "$source_tree"/_targets/meta/meta archive/targets-meta
cp "$source_tree"/_targets/objects/{workset*democracy*,sampled_htids,info_sample} archive/
test -s archive/sampled_htids
cp "$root/raw-hathifiles/hathi_full_20230101.txt.gz" archive/
sha256sum "$root/containers/demagogues.sif" > archive/container.sha256
tar -cf worksets.tar archive
echo "July archive complete $(date -u)"
# One sequential directory walk, without issuing a stat for every EF file.
(cd "$root/hathi-ef" && find . -name '*.json.bz2' -printf '%P\n') | gzip -1 > local.paths.gz.part &
walk=$!
for v in 2020.03 2025.04; do
  for name in ids file_listing; do
    file="$v.$name"
    rsync --contimeout=30 --timeout=180 --partial "data.analytics.hathitrust.org::features-$v/listing/$name.txt" "$file.txt"
    test -s "$file.txt"
    gzip -1c "$file.txt" > "$file.gz.part"
    mv "$file.gz.part" "$file.gz"
    wc -l "$file.txt"
  done
done
wait "$walk"
mv local.paths.gz.part local.paths.gz
gzip -dc local.paths.gz | wc -l
sha256sum worksets.tar *.gz > SHA256SUMS
date -u
