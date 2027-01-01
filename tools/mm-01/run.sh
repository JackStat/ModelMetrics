#!/bin/sh
# Run from tools/mm-01. Each run gets separate packages and evidence.
set -eu
commit=3da8b8452deef2b0775348318b6f035ebf71765a
sha=5e06f1926aebca5654e1329c66ef19b04058376b2277ebb16e3bf8c208d73457
mkdir -p .local
run=$(mktemp -d .local/run.XXXXXXXX)
echo "Writing $run"
release=.local/ModelMetrics_1.2.2.2.tar.gz
if [ ! -f "$release" ]; then
  curl -fsSL "https://cran.r-project.org/src/contrib/ModelMetrics_1.2.2.2.tar.gz" -o "$run/cran.tar.gz" ||
    curl -fsSL "https://cran.r-project.org/src/contrib/Archive/ModelMetrics/ModelMetrics_1.2.2.2.tar.gz" -o "$run/cran.tar.gz"
  # Publish only a verified download to the cache shared with inventory.R.
  printf '%s  %s\n' "$sha" "$run/cran.tar.gz" | shasum -a 256 -c -
  mv "$run/cran.tar.gz" "$release"
else
  printf '%s  %s\n' "$sha" "$release" | shasum -a 256 -c -
fi
git -C ../.. archive --format=tar.gz --prefix=ModelMetrics/ -o "$PWD/$run/github.tar.gz" "$commit"
if [ -f /opt/homebrew/opt/libomp/include/omp.h ]; then
  export PKG_CPPFLAGS="-I/opt/homebrew/opt/libomp/include ${PKG_CPPFLAGS:-}"
fi
capture() {
  log=$1
  shift
  status=0
  "$@" > "$log.log" 2>&1 || status=$?
  printf '%s\n' "$status" > "$log.status"
  if [ "$status" -ne 0 ]; then
    echo "Exit $status in $log.log" >&2
    return 1
  fi
}
failed=0
baseline() {
  lib=$run/$1
  out=$run/evidence/$1-$2
  mkdir -p "$lib" "$out"
  capture "$out/install" R CMD INSTALL --library="$lib" "$3"
  for mode in api caret direct; do
    capture "$out/$mode" Rscript --vanilla observe.R "$lib" "$2" "$out" "$mode" || failed=1
  done
}
baseline cran 1.2.2.2 "$release"
baseline github 1.2.3 "$run/github.tar.gz"
if [ "$failed" -ne 0 ]; then exit 1; fi
python3 compare.py "$run/evidence"
