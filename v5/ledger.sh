#!/bin/bash
# Preserve the transfer audit separately from the result bundles.
set -euo pipefail
umask 077
export PYTHONPATH="$PWD/source/worksets"
test ! -e ledger.tar.gz
mkdir -p state/recovery
for group in b c d e f; do
  cp "state/$group/reconciled.tsv" "state/recovery/$group.tsv"
done
python3 -Bu v5/reconcile.py verify | tee state/recovery/summary.txt
cp logs/lf-design-*.log logs/lf-reconcile-*.log state/recovery/
tar -cf - state/recovery | pigz -p 2 -1 > ledger.tar.gz.part
mv ledger.tar.gz.part ledger.tar.gz
sha256sum ledger.tar.gz > ledger.sha256
