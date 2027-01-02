#!/bin/sh
# Run the whole benchmark. Usage: sh tools/mm-25/run.sh BASELINES CANDIDATE OUT
# BASELINES comes from setup.sh and CANDIDATE is the library of tools/ci/build.R.
# Nothing else should run on the computer at the same time.
set -eu
base=$1 candidate=$2 out=$3
mkdir -p "$out"
export OPENBLAS_NUM_THREADS=1 VECLIB_MAXIMUM_THREADS=1
Rscript --vanilla tools/mm-25/environment.R > "$out/environment.txt"
cat "$out/environment.txt"
sizes=${SIZES:-1000,10000,100000,1000000,5000000}
[ -f "$base/inputs/done" ] || { Rscript --vanilla tools/mm-25/inputs.R "$base/inputs" "$sizes"; touch "$base/inputs/done"; }
header='build\tthreads\tcase\trows\tround\tbatch\tms\tbytes\tgap\tstatus\n'
# shellcheck disable=SC2059
printf "$header" > "$out/times.tsv"
time_build() { # build threads round [sizes] [cases]
  case $1 in candidate) lib=$candidate ;; *) lib=$base/$1 ;; esac
  Rscript --vanilla tools/mm-25/time.R "$lib" "$1" "$base/inputs" "${BATCHES:-3}" "$3" "$2" "${4:-$sizes}" ${5:+"$5"} >> "$out/times.tsv"
}
# Fresh sessions in a new order each round, so that a slow spell hits them all.
round=0
for order in "cran github candidate" "candidate cran github" "github candidate cran"; do
  round=$((round + 1))
  for build in $order; do time_build "$build" one "$round"; done
  # The 1.x builds rank scores with data.table, which may use several threads.
  for build in $order; do time_build "$build" default "$round" "${DEFAULT_SIZES:-100000,1000000}" '^auc_uniform$|^gini$|^mauc_10'; done
done
Rscript --vanilla tools/mm-25/summarize.R "$out"
Rscript --vanilla tools/mm-25/tasks.R "$candidate" "$out/tasks.tsv" "${TASK_SIZES:-1000,100000,1000000}"
Rscript --vanilla tools/mm-25/sweep.R "$candidate" "$out/sweep.tsv" 2> "$out/sweep.log" || { cat "$out/sweep.log"; exit 1; }
if [ -x /usr/bin/time ]; then sh tools/mm-25/peak.sh "$base" "$candidate" "$out/peak.tsv"; fi
