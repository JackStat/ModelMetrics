#!/bin/sh
# Diagnostic build only. No production Makevars or global thread settings.
set -eu
dir="$PWD/artifacts/mm-10"
mkdir -p "$dir/library" "$dir/probe"
archive="$PWD/artifacts/$(cat artifacts/archive.txt)"
case $(uname -s) in
  Darwin)
    omp=${LIBOMP_PREFIX:-$(brew --prefix libomp)}
    flags="-Xpreprocessor -fopenmp -I$omp/include"
    libs="-L$omp/lib -lomp"
    ;;
  *) flags=-fopenmp; libs=-fopenmp ;;
esac
export PKG_CXXFLAGS="$flags" PKG_LIBS="$libs"
cp tools/mm-10/team.cpp "$dir/probe/"
(cd "$dir/probe" && R CMD SHLIB --preclean team.cpp)
R CMD INSTALL --preclean --library="$dir/library" "$archive" > "$dir/install.log" 2>&1 || {
  tail -30 "$dir/install.log"; exit 1
}
# Verify the production translation units were compiled with the flag too.
for file in auc_.cpp weighted_auc.cpp bridge.cpp; do
  grep -F -- "-fopenmp" "$dir/install.log" | grep -F -- "-c $file" >/dev/null
done
for n in 1 2 4; do
  OMP_DYNAMIC=FALSE OMP_NUM_THREADS=$n Rscript --vanilla tools/mm-10/verify.R "$dir/library" "$dir/probe/team" "$n" > "$dir/openmp-$n.txt"
  cat "$dir/openmp-$n.txt"
  # Compare the exact recorded results, excluding the build label.
  if [ -f artifacts/review/serial-ranking.txt ]; then
    tail -n +2 artifacts/review/serial-ranking.txt > "$dir/reference.txt"
    tail -n +2 "$dir/openmp-$n.txt" | diff -u "$dir/reference.txt" -
  fi
done
