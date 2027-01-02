#!/bin/sh
# Peak memory of whole R processes, three per call. Usage: sh tools/mm-25/peak.sh BASELINES CANDIDATE OUT.tsv
set -eu
base=$1 candidate=$2 out=$3
case "$(uname)" in Darwin) flag=-l ;; *) flag=-v ;; esac
peak() {
  case $1 in candidate) lib=$candidate ;; *) lib=$base/$1 ;; esac
  log=$(mktemp)
  /usr/bin/time "$flag" Rscript --vanilla tools/mm-25/peak.R "$lib" "$2" 2> "$log"
  bytes=$(awk '/maximum resident set size/ { print $1 } /Maximum resident set size/ { print $NF * 1024 }' "$log")
  printf '%s\t%s\t%s\n' "$1" "$2" "$bytes"
  rm -f "$log"
}
printf 'build\tcall\tbytes\n' > "$out"
# Memory does not depend on what else runs, so the builds share the computer.
for call in none auc gini brier logLoss recall none_2_classes mlogLoss_2_classes none_10_classes mauc_10_classes mlogLoss_10_classes; do
  for run in 1 2 3; do
    for build in cran github candidate; do peak "$build" "$call" >> "$out" & done
    wait
  done
done
Rscript --vanilla -e 'x <- read.delim(commandArgs(TRUE)); m <- tapply(x$bytes, x[c("call", "build")], median) / 1e6; print(round(m[unique(x$call), c("cran", "github", "candidate")]))' "$out"
