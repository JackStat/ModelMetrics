#!/bin/sh
set -eu
log=artifacts/wrong-expectation.log
if Rscript --vanilla tools/ci/label-test.R --wrong > "$log" 2>&1; then
  echo "The wrong expected value passed" >&2
  exit 1
else
  echo "Negative control exited $?" >> "$log"
fi
cat "$log"
# A setup failure must not count as the intended assertion failure.
grep -F '0.75' "$log" >/dev/null
grep -F '0.25' "$log" >/dev/null
Rscript --vanilla tools/ci/label-test.R > artifacts/correct-expectation.log 2>&1 || {
  cat artifacts/correct-expectation.log
  exit 1
}
cat artifacts/correct-expectation.log
