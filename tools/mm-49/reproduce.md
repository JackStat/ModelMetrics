# Repeat the release review

Use a clean R library for each ModelMetrics version. The [package inventory](evidence/licenses.txt)
records the local versions. Install Rcpp, data.table, testthat, lme4, gbm,
randomForest, rpart, covr and the dependencies of the downstream packages.
Run from the root of this worktree. The recheck uses the retained GitHub
archive, not a newly built tarball with the same version number.

## Verify and install

The local cache is ignored by Git. If absent, use `gh run download` for
the **source** artifact from each run, or obtain the retained bytes from
the review owner. The candidate and superseded tarballs have the same file
name. Keep them in different directories. The audit verifies both SHA-256
digests, both internal manifests and the candidate's tracked package files.

```sh
set -eu
review="$PWD/tools/mm-49"
out=$(mktemp -d)
tarball=ModelMetrics_1.2.2.3.tar.gz
new="$review/.local/53215859968/$tarball"
first="$review/.local/53215340738/$tarball"
for run in 53215859968 53215340738; do
  dest="$review/.local/$run"
  if [ ! -f "$dest/$tarball" ]; then
    gh run download "$run" -R JackStat/ModelMetrics -n source -D "$dest"
  fi
done
python3 "$review/audit.py" "$new" "$first"
(cd "$out" && _R_CHECK_CRAN_INCOMING_REMOTE_=false R CMD check --as-cran --no-manual "$new")
lib="$out/ModelMetrics.Rcheck"
Rscript --vanilla tools/mm-48/review.R "$lib"
Rscript --vanilla "$review/interface.R" "$lib" > "$out/api.txt"
diff "$review/evidence/api.txt" "$out/api.txt"
Rscript --vanilla "$review/coverage.R" "$new" "$out"
# Apple clang and xcrun on macOS
sh "$review/ubsan.sh" "$new" "$out/ubsan"
```

## Check the release blockers

Run `Rscript --vanilla "$review/blockers.R" "$lib"` and repeat with
the baseline library. This command exits 1 when any reference comparison
fails. Both reviewed builds failed all six comparisons. Keep the exit
status visible when assessing a replacement build.

For the synthetic author probe, use the supplied team kit's
`openval/ce_probe.R` with SHA-256
`4bfeca8cdea4d95327dc290d58c91ae196446e2d9b17480350192c28f8df1b15`.
Run it with the baseline library and `observe`, then the candidate library
and `require`. The original Atorus test is unavailable.

## Compare downstream behavior

Use the [pinned CRAN baseline](https://github.com/JackStat/ModelMetrics/blob/c94c9de93b5e3724ff50f63745c4c54d104d1a0f/tools/mm-01/README.md)
and the downstream versions in [the index](evidence/dependencies.txt).
Set `base` to the directory containing the installed 1.2.2.2 package,
`deps` to the library containing the nine consumers, and `sources` to
their checksum-verified source archives. The scripts run each build in a
fresh process. The selected upstream tests use their original sources.

```sh
for version in 1.2.2.2 1.2.2.3; do
  if [ "$version" = 1.2.2.2 ]; then mm="$base"; else mm="$lib"; fi
  Rscript --vanilla "$review/downstream.R" "$mm" "$deps" "$version"
  for pkg in Dyn4cast interflex bigstatsr; do
    Rscript --vanilla "$review/smoke.R" "$mm" "$deps" "$pkg" "$sources"
  done
done
```

Repeat the [caret control](https://github.com/JackStat/ModelMetrics/blob/c94c9de93b5e3724ff50f63745c4c54d104d1a0f/tools/mm-01/issue23.R)
with `mode = "direct"` in each process. For existing defects, compare
[the MM-02 calls](https://github.com/JackStat/ModelMetrics/blob/c94c9de93b5e3724ff50f63745c4c54d104d1a0f/tools/mm-02/observe.R)
against both libraries. Prior to any submission, rerun with full manual
generation and remote checks, refresh dependency indexes, check real
release metadata and secure independent sign-off.
