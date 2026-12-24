#!/bin/bash
set -euo pipefail
umask 077
test ! -e pilot.tar.gz
test -s results/context.rds
test "$(find results -name 'fit-*.rds'|wc -l)" -eq 90
mkdir -p lists
for year in 1830 1860 1900 1940 1970 2000; do
  cp "source/lists/democracy-$year.tsv.gz" "old/lists/liberty-$year.tsv.gz" "old/lists/freedom-$year.tsv.gz" lists/
done
tar -cf - state design lists results | pigz -p 2 -1 > pilot.tar.gz.part
mv pilot.tar.gz.part pilot.tar.gz
sha256sum pilot.tar.gz > pilot.sha256
cat pilot.sha256
