#!/bin/bash
# In a new private directory next to the frozen 20-decade run.
set -euo pipefail
umask 077
base="../shared20-20261222"
test ! -e jobs
mkdir -p checks design logs results
link() {
  if test -L "$2"; then test "$(readlink "$2")" = "$1"; else ln -s "$1" "$2"; fi
}
for p in old v6 penalty; do link "$base/$p" "$p"; done
for y in 1900 1910 1920 1930 1940 1950; do
  if [[ "$y" = 1900 || "$y" = 1940 ]]; then src="$base/pilot"; else src="$base/complete"; fi
  test -s "$src/design/$y/members.tsv"
  link "../$src/design/$y" "design/$y"
  for file in "$src/checks/$y".{tsv,vocab} "$src/checks/$y"-*.{bin,map}; do
    test -s "$file"
    link "../$file" "checks/${file##*/}"
  done
  test -s "checks/$y.tsv"
  test -s "checks/$y.vocab"
done
sha256sum *.sh *.R *.tsv plan.md v6/{fit,refit,shared}.R penalty/common.R > frozen.sha256
