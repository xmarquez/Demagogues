#!/bin/bash
set -euo pipefail
umask 077
case "$1" in
 pilot)
   files=(results/strict-{1830,1860,1900,1940,1970,2000}-*.rds)
   test "${#files[@]}" = 90 ;;
 design)
   files=(state/*.tsv state/frozen.sha256)
   for y in 1820 1840 1850 1870 1880 1890 1910 1920 1930 1950 1960 1980 1990 2010; do
     files+=(design/$y/draw.tsv design/$y/members.tsv)
   done ;;
 extended)
   files=(results/{strict,refit,pages}-{1820,1840,1850,1870,1880,1890,1910,1920,1930,1950,1960,1980,1990,2010}-*.rds)
   test "${#files[@]}" = 462 ;;
 *) exit 1 ;;
esac
tar -cf "$1.tar" "${files[@]}"
sha256sum "$1.tar" > "$1.sha256"
