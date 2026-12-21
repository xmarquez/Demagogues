#!/bin/bash
# Export only completed windows and frozen inputs to a private archive.
set -euo pipefail
umask 077
name=$1
shift
[[ $name =~ ^[a-z0-9]+$ ]]
test "$#" -gt 0
test ! -e "$name.tar.gz"
files=()
for wave in "$@"; do
  [[ $wave =~ ^[a-z0-9]+$ ]]
  files+=("state/$wave")
  while read -r item; do
    files+=("design/$item" "raw/$item.tsv.gz" "lists/$item.tsv.gz")
    for i in {1..5}; do
      files+=("results/$item/linear-$i.rds" "results/$item/tree-$i.rds")
    done
  done < "state/$wave/requested"
done
tar -cf - "${files[@]}" | pigz -p 2 -1 > "$name.tar.gz.part"
mv "$name.tar.gz.part" "$name.tar.gz"
sha256sum "$name.tar.gz" > "$name.sha256"
cat "$name.sha256"
ls -lh "$name.tar.gz"
