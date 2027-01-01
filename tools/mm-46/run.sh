#!/bin/sh
# Usage from tools/mm-46: sh run.sh ../mm-01/.local/run.XXXXXXXX
set -eu
base=${1:?Supply the directory printed by the MM-01 runner}
mkdir -p .local
out=$(mktemp -d .local/run.XXXXXXXX)
echo "Writing $out"
failed=0
for build in cran-1.2.2.2 github-1.2.3; do
  mkdir "$out/$build"
  code=0
  Rscript --vanilla reproduce.R "$base" "$build" "$out/$build" > "$out/$build/run.log" 2>&1 || code=$?
  printf '%s\n' "$code" > "$out/$build/exit.status"
  cat "$out/$build/run.log"
  if [ "$code" -ne 0 ]; then failed=1; fi
done
if [ "$failed" -ne 0 ]; then exit 1; fi
Rscript --vanilla compare.R "$out"
