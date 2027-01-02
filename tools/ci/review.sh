#!/bin/sh
set -eu
mkdir -p artifacts/review
Rscript --vanilla tools/mm-51/test-compare.R
Rscript --vanilla tools/mm-02/observe.R artifacts/library > artifacts/review/observations.log
(cd tools/mm-46 && Rscript --vanilla reproduce.R ../../artifacts/library checkout ../../artifacts/review)
Rscript --vanilla tools/ci/review.R > artifacts/review/summary.txt || {
  cat artifacts/review/summary.txt
  exit 1
}
cat artifacts/review/summary.txt
Rscript --vanilla tools/mm-06/verify.R
Rscript --vanilla tools/mm-07/verify.R
Rscript --vanilla tools/mm-08/verify.R
Rscript --vanilla tools/mm-09/verify.R > artifacts/review/fitted-metrics.txt
cat artifacts/review/fitted-metrics.txt
Rscript --vanilla tools/mm-10/verify.R > artifacts/review/serial-ranking.txt
cat artifacts/review/serial-ranking.txt
Rscript --vanilla tools/mm-11/verify.R > artifacts/review/ranking.txt
cat artifacts/review/ranking.txt
Rscript --vanilla tools/mm-12/verify.R > artifacts/review/auc-routes.txt
cat artifacts/review/auc-routes.txt
Rscript --vanilla tools/mm-13/verify.R > artifacts/review/weighted-ranking.txt
cat artifacts/review/weighted-ranking.txt
Rscript --vanilla tools/mm-49/blockers.R artifacts/library > artifacts/review/numerical-checks.txt
cat artifacts/review/numerical-checks.txt
mkdir -p artifacts/review/mm-51
Rscript --vanilla tools/mm-51/audit.R artifacts/library artifacts/review/mm-51 --check-cases
Rscript --vanilla tools/mm-14/verify.R > artifacts/review/ranking-curves.txt
cat artifacts/review/ranking-curves.txt
Rscript --vanilla tools/mm-15/verify.R > artifacts/review/gains.txt
cat artifacts/review/gains.txt
Rscript --vanilla tools/mm-16/verify.R > artifacts/review/multiclass-auc.txt
cat artifacts/review/multiclass-auc.txt
Rscript --vanilla tools/mm-20/verify.R > artifacts/review/combined.txt
cat artifacts/review/combined.txt
Rscript --vanilla tools/mm-21/verify.R > artifacts/review/grouped.txt
cat artifacts/review/grouped.txt
Rscript --vanilla tools/mm-22/verify.R > artifacts/review/calibration.txt
cat artifacts/review/calibration.txt
Rscript --vanilla tools/mm-23/verify.R > artifacts/review/block-kernels.txt
cat artifacts/review/block-kernels.txt
Rscript --vanilla tools/mm-24/verify.R > artifacts/review/threads.txt
cat artifacts/review/threads.txt
Rscript --vanilla tools/mm-25/tables.R check > artifacts/review/benchmark-tables.txt
tail -n 1 artifacts/review/benchmark-tables.txt
Rscript --vanilla tools/mm-26/verify.R > artifacts/review/help-pages.txt
cat artifacts/review/help-pages.txt
Rscript --vanilla tools/mm-27/verify.R > artifacts/review/guides.txt
cat artifacts/review/guides.txt
