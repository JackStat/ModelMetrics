#!/bin/sh
# Run from the repository root. Use a new output directory on each attempt.
set -eu
if [ "$#" -lt 5 ] || [ "$#" -gt 6 ]; then
  echo 'Usage: sh tools/mm-51/run.sh archive sha256 commit actions_run_id new_directory [--trial]' >&2
  exit 2
fi
case "$4" in ''|*[!0-9]*) echo 'Expected numeric Actions run ID' >&2; exit 2;; esac
case "${6:-}" in ''|--trial) ;; *) exit 2;; esac
root=$PWD
scripts=$(cd "$(dirname "$0")" && pwd)
mkdir "$5"
out=$(cd "$5" && pwd)
archive="$out/$(basename "$1")"
cp "$1" "$archive"
python3 "$scripts/verify.py" "$archive" "$2" "$3" ${6:+"$6"} > "$out/identity.txt"
echo "https://github.com/JackStat/ModelMetrics/actions/runs/$4" >> "$out/identity.txt"
cat "$out/identity.txt"

# Only installed dependencies are reused. No previously installed ModelMetrics
# package can satisfy the namespace or native library checks in audit.R.
mkdir "$out/library"
export R_LIBS_USER="$out/library"
if [ -d "$root/tools/mm-01/.local/extras" ]; then
  export R_LIBS="$root/tools/mm-01/.local/extras${R_LIBS:+:$R_LIBS}"
fi
R CMD INSTALL --preclean --install-tests --library="$out/library" "$archive" > "$out/install.log" 2>&1
Rscript --vanilla -e '
  lib <- normalizePath(commandArgs(TRUE)[1])
  .libPaths(c(lib, .libPaths()))
  library(ModelMetrics, lib.loc = lib, warn.conflicts = FALSE)
  testthat::test_dir(file.path(lib, "ModelMetrics", "tests", "testthat"),
                     load_package = "installed", package = "ModelMetrics",
                     reporter = "summary", stop_on_failure = TRUE)
' "$out/library" > "$out/suite.log" 2>&1 || { cat "$out/suite.log"; exit 1; }
Rscript --vanilla "$scripts/audit.R" "$out/library" "$out" > "$out/audit.log" 2>&1 || {
  cat "$out/audit.log"
  exit 1
}
cat "$out/audit.log"
# The review records a hold if any check fails or an interface lacks a case.
# Independent human approval remains a separate step even with full parity.
test ! -f "$out/HOLD"
