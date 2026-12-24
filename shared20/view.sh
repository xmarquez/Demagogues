#!/bin/bash
# Run from the isolated run root. Each directory is private to this study.
set -euo pipefail
umask 077
view=$1
[[ "$view" = complete || "$view" = recovered ]]
mkdir "$view"
mkdir "$view"/{state,checks}
for p in cache old source v6 penalty shared20 results logs; do ln -s "../$p" "$view/$p"; done
PYTHONPATH="$PWD:$PWD/old:$PWD/source/worksets" python3 -Bu shared20/complete.py "$view"
