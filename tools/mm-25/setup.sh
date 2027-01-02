#!/bin/sh
# Install the two 1.x builds in their own libraries. Usage: sh tools/mm-25/setup.sh OUT [CRAN_ARCHIVE]
# Without an archive, this downloads 1.2.2.2 from CRAN. Either way its checksum has to match MM-01.
set -eu
out=$1 archive=${2:-}
mkdir -p "$out/cran" "$out/github" "$out/source"
if [ -z "$archive" ]; then
  archive=$out/source/ModelMetrics_1.2.2.2.tar.gz
  Rscript --vanilla -e 'for (u in paste0("https://cran.r-project.org/src/contrib/", c("", "Archive/ModelMetrics/"), "ModelMetrics_1.2.2.2.tar.gz")) if (!inherits(try(download.file(u, commandArgs(TRUE), mode = "wb", quiet = TRUE)), "try-error")) break' "$archive"
fi
want=5e06f1926aebca5654e1329c66ef19b04058376b2277ebb16e3bf8c208d73457
if command -v sha256sum > /dev/null; then got=$(sha256sum "$archive"); else got=$(shasum -a 256 "$archive"); fi
[ "${got%% *}" = "$want" ] || { echo "Unexpected checksum for $archive" >&2; exit 1; }
git archive --prefix=ModelMetrics/ 3da8b8452deef2b0775348318b6f035ebf71765a | tar -xf - -C "$out/source"
# Both builds include omp.h without using OpenMP. Apple's compiler lacks it.
if [ "$(uname)" = Darwin ]; then
  omp=$(brew --prefix libomp)
  export PKG_CPPFLAGS="-I$omp/include ${PKG_CPPFLAGS:-}"
fi
install() { # build source
  R CMD INSTALL --no-docs --library="$out/$1" "$2" > "$out/$1.log" 2>&1 || { cat "$out/$1.log"; return 1; }
}
install cran "$archive"
install github "$out/source/ModelMetrics"
