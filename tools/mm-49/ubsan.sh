#!/bin/sh
set -eu
root=$PWD
archive=$1
out=$2
mkdir -p "$out/lib" "$out/src"
out=$(cd "$out" && pwd)
runtime=$(xcrun clang++ -print-resource-dir)/lib/darwin
printf '%s\n' 'PKG_CXXFLAGS += -fsanitize=undefined -fno-sanitize-recover=undefined' \
  "PKG_LIBS += -fsanitize=undefined -Wl,-rpath,$runtime" > "$out/Makevars"
export R_MAKEVARS_USER="$out/Makevars"
export UBSAN_OPTIONS=halt_on_error=1:print_stacktrace=1
R CMD INSTALL --preclean --library="$out/lib" "$archive" > "$out/build.log" 2>&1
tar -xzf "$archive" -C "$out/src" ModelMetrics/tests
otool -L "$out/lib/ModelMetrics/libs/ModelMetrics.so" | grep libclang_rt.ubsan_osx
Rscript --vanilla "$root/tools/mm-48/review.R" "$out/lib"
Rscript --vanilla -e 'args<-commandArgs(TRUE); .libPaths(c(args[1],.libPaths())); library(ModelMetrics,lib.loc=args[1]); testthat::test_dir(args[2],load_package="installed",package="ModelMetrics",stop_on_failure=TRUE,reporter="summary")' "$out/lib" "$out/src/ModelMetrics/tests/testthat"
