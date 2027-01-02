#!/bin/sh
# Compare two installed libraries. Usage: sh tools/mm-23/trace.sh BEFORE AFTER OUT
set -eu
before=$1 after=$2 out=$3
mkdir -p "$out"
export OMP_NUM_THREADS=1 OPENBLAS_NUM_THREADS=1 VECLIB_MAXIMUM_THREADS=1
: > "$out/times.tsv"
# Fresh processes in alternating order, so that a slow spell hits both.
for order in "before after" "after before" "before after"; do
  for label in $order; do
    eval "lib=\$$label"
    Rscript --vanilla tools/mm-23/calls.R "$lib" "$label" "${ROWS:-1000,100000,1000000}" "${BATCHES:-3}" >> "$out/times.tsv"
  done
done
case "$(uname)" in Darwin) flag=-l ;; *) flag=-v ;; esac
peak() {
  log=$(mktemp)
  /usr/bin/time "$flag" Rscript --vanilla tools/mm-23/peak.R "$2" "$3" "$4" 2> "$log"
  bytes=$(awk '/maximum resident set size/ { print $1 } /Maximum resident set size/ { print $NF * 1024 }' "$log")
  printf '%s\t%s\t%s\t%s\n' "$1" "$4" "$3" "$bytes"
  rm -f "$log"
}
: > "$out/peak.tsv"
for call in none auc auc_weighted brier logLoss calibration curves gains report report_ks report_groups report_groups_ks; do
  # Memory does not depend on what else is running, so share the processors.
  for run in 1 2 3; do
    peak before "$before" 1000000 "$call" >> "$out/peak.tsv" &
    peak after "$after" 1000000 "$call" >> "$out/peak.tsv" &
  done
  wait
done
Rscript --vanilla tools/mm-23/summarize.R "$out"
