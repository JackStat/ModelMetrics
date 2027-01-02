# Repeat the archive audit

Start at the repository root with Python 3.9+, Git history containing the
reviewed commit, R, a C++ compiler, Rcpp, data.table, testthat, jsonlite,
gbm, lme4, randomForest and rpart. See the [observed versions and licenses](evidence/dependencies.tsv).
The scripts reuse installed dependencies and create a fresh ModelMetrics
installation. The runner verifies the loaded namespace and native library
paths. Use only a trusted, reviewed source archive.

## Choose the fixture revision

For current development and future candidates, run `tools/mm-51/run.sh`
from the reviewed checkout. The [current tree cases](inputs.md#tree-fixtures-after-mm-09)
test classification and regression separately.

For the two historical rehearsals below, use the last revision of the
112-case runner before the tree fixtures changed. Each example extracts
only the audit scripts into its temporary directory. Run the commands
from the repository root so the verifier can still read Git history.

## Repeat the integration rehearsal

For development build `6a1e99d`, download the Ubuntu release artifact and
verify the tarball against the digest recorded at the time of the audit.
Keep a private archive copy for use after artifact expiry.

```sh
out=$(mktemp -d)
gh run download 53221784196 -R JackStat/ModelMetrics -n check-ubuntu-latest-release -D "$out"
archive="$out/ModelMetrics_1.2.3.tar.gz"
sha=4487599ae4123fefb64334b2a088a13b99ea3299430fd122bb5c3b06885d9009
commit=6a1e99d6d21186b212ebf6961ea1730ea34ffb07
git archive 9f21afb899c49002eabcba40feffd03d0705909f tools/mm-51/run.sh tools/mm-51/verify.py tools/mm-51/audit.R tools/mm-51/cases.R | tar -x -C "$out"
sh "$out/tools/mm-51/run.sh" "$archive" "$sha" "$commit" 53221784196 "$out/review" --trial
```

Expect exit 1 with a completed suite and 30 entries in `review/HOLD`.
Inspect the installation, suite and audit logs. Compare case IDs and statuses
with the [integration evidence](evidence/integration-6a1e99d/) before interpreting the exit code.

## Repeat the original MM-50 rehearsal

The GitHub CLI may require sign-in. Use the retained source bytes when
the [Linux artifact](https://github.com/JackStat/ModelMetrics/actions/runs/53218653233/artifacts/18431684470)
expires. The hash refers to the tarball inside the artifact.

```sh
out=$(mktemp -d)
gh run download 53218653233 -R JackStat/ModelMetrics -n check-ubuntu-latest-release -D "$out"
archive="$out/ModelMetrics_1.2.3.tar.gz"
sha=d3d9bfb44e5ae24aa3e9056be7c6188b9021bb4dfd494c782ba4eba460710e0c
commit=c975d025cda65541aa8d63d0f5b9b44505d8c07a
git archive 9f21afb899c49002eabcba40feffd03d0705909f tools/mm-51/run.sh tools/mm-51/verify.py tools/mm-51/audit.R tools/mm-51/cases.R | tar -x -C "$out"
sh "$out/tools/mm-51/run.sh" "$archive" "$sha" "$commit" 53218653233 "$out/review" --trial
```

Expect **exit 1** and a populated `review/HOLD` on this rehearsal. An
installation or script failure also exits nonzero. Inspect `install.log`,
`suite.log`, `audit.log` and the recorded IDs before interpreting the result.
Compare the tables to [the preserved output](evidence). The temporary
installation, raw logs and archive should stay out of Git.

## Audit a future 2.0 candidate

1. Obtain the frozen source, expected digest, full commit and Actions run
   from the release owner. Independently confirm the run's head SHA, artifact
   and job logs. The numeric run ID passed to the script is a reference.
2. Run the current `sh tools/mm-51/run.sh` with the new values, a fresh output directory and
   **without** `--trial`. The [verifier](verify.py) rejects a different
   version family, digest, unreviewed file membership or changed content.
   It permits R-generated DESCRIPTION fields and folding, records CRLF-only
   text differences and verifies an internal MD5 manifest if supplied.
   When the reviewed commit excludes `^vignettes/articles$` in `.Rbuildignore`,
   the verifier expects those site-only files to be absent. Regular vignettes
   remain part of the comparison.
   Review the generated author, maintainer, compilation and packaging
   fields separately. Examine new build outputs before revising the file list.
3. The [audit](audit.R) compares observed signatures with the development
   baseline. Inspect new and removed interfaces, every numerical discrepancy
   and all warnings. Review any legitimate API change against the approved
   contract. Update the examples and baseline deliberately. A green rehearsal
   alone cannot approve a release.
4. Run full `R CMD check --as-cran` on the exact bytes, including the manual
   and remote checks. Record operating systems, compilers, flags, runtime
   libraries, licenses, downstream dispositions, coverage, serial and parallel
   repeats and sanitizer findings. Match the archive digest across jobs or
   document each rebuild separately. Test examples and the final preview.
5. Retain a fresh copy of the [index](README.md) and case tables per digest.
   A second reviewer must independently rerun and record their name, date,
   source hash, platform, result, exclusions and decision for each case.
   Retain discrepancies, rollback instructions and the owner’s release
   disposition. Keep correspondence separate from the shareable packet.
