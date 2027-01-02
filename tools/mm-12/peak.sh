#!/bin/sh
set -eu
previous=$1
out=$2
mkdir -p "$out"
case "$(uname)" in
  Darwin) flag=-l ;;
  Linux) flag=-v ;;
  *) exit 1 ;;
esac
printf 'n\tshape\tmethod\tpeak_bytes\n' > "$out/peak.tsv"
for shape in ordered reversed tied integer grid sparse uniform skew collision cap extreme; do
  for method in mm11 mm12; do
    lib=artifacts/library
    if [ "$method" = mm11 ]; then lib=$previous; fi
    /usr/bin/time "$flag" Rscript --vanilla tools/mm-12/rss.R "$lib" 1000000 "$shape" 2> "$out/rss.log"
    peak=$(awk '/maximum resident set size/ { print $1 }
                /Maximum resident set size/ { print $NF * 1024 }' "$out/rss.log")
    test -n "$peak"
    printf '1000000\t%s\t%s\t%s\n' "$shape" "$method" "$peak" >> "$out/peak.tsv"
  done
done
