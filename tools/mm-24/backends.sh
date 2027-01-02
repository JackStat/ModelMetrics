#!/bin/sh
# Time the schedulers that this computer has. Usage: sh tools/mm-24/backends.sh OUT
# OpenMP and oneTBB are only used here. Neither is part of the package build.
set -eu
out=$1
mkdir -p "$out"
cxx=${CXX:-c++} flags="-std=c++17 -O2 -Isrc -pthread" libraries=
if [ "$(uname)" = Darwin ]; then
  omp=$(brew --prefix libomp 2>/dev/null || true)
  if [ -n "$omp" ] && [ -d "$omp/lib" ]; then
    flags="$flags -Xpreprocessor -fopenmp -I$omp/include"
    libraries="-L$omp/lib -lomp -Wl,-rpath,$omp/lib"
  fi
else
  flags="$flags -fopenmp"
fi
tbb=$(Rscript --vanilla -e 'cat(system.file(package = "RcppParallel"))' 2>/dev/null || true)
if [ -n "$tbb" ] && [ -d "$tbb/include/tbb" ]; then
  flags="$flags -DWITH_TBB -isystem $tbb/include"
  libraries="$libraries -L$tbb/lib -ltbb -Wl,-rpath,$tbb/lib"
fi
# shellcheck disable=SC2086
"$cxx" $flags tools/mm-24/backends.cpp $libraries -o "$out/backends"
{
  "$cxx" --version | head -1
  if [ "$(uname)" = Darwin ]; then sysctl -n machdep.cpu.brand_string; else sed -n 's/^model name[^:]*: //p' /proc/cpuinfo | head -1; fi
  echo "$(getconf _NPROCESSORS_ONLN) processors"
  "$out/backends" "${GROUPS_PER_RUN:-100}"
} | tee "$out/backends-$(uname -m).txt"
