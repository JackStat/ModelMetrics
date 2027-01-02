#!/bin/sh
# Report which kernel loops the compiler vectorizes at -O2 and time the three
# hottest ones. Needs only a C++17 compiler. Usage: sh tools/mm-23/kernels.sh OUT
set -eu
out=$1
mkdir -p "$out"
cxx=${CXX:-c++}
name=$(basename "$cxx")-$(uname -m)
if "$cxx" --version | grep -qi clang; then report='-Rpass=loop-vectorize|slp-vectorizer'; else report=-fopt-info-vec-optimized; fi
"$cxx" -std=c++17 -O2 -Wall -Wextra -Isrc "$report" tools/mm-23/kernels.cpp -o "$out/kernels" 2> "$out/$name.log"
{
  "$cxx" --version | head -1
  if [ "$(uname)" = Darwin ]; then sysctl -n machdep.cpu.brand_string; else sed -n 's/^model name[^:]*: //p' /proc/cpuinfo | head -1; fi
  echo "Vectorized lines by file, with the default -O2 and no processor flags"
  grep -oE 'src/core/[a-z_]+\.hpp:[0-9]+' "$out/$name.log" | sort -u | cut -d: -f1 | uniq -c
  for run in 1 2 3; do "$out/kernels"; done
} | tee "$out/$name.txt"
