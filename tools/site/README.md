# ModelMetrics site build

The site uses pkgdown for reference and article HTML, then applies the custom
theme and adds a single-file preview.

Build from the package root with an installed copy of this checkout:

```sh
R CMD INSTALL --preclean --clean .
Rscript --vanilla tools/site/build.R
python3 tools/site/render.py
```

The R build needs `pkgdown`, `knitr`, and `rmarkdown`; the renderer needs
Python 3, `lxml`, and Pandoc on the executable path. The installed package
version must match `DESCRIPTION`.
The build writes the regular pkgdown site to `docs/`, the themed pages to
`site-output/`, and the standalone preview to `ModelMetrics-Preview.html`.
Those generated outputs are ignored by Git. Keep the font license with the
bundled DM Sans files in `assets/`.

The reference interaction code lives in `pkgdown/extra.js` and
`pkgdown/extra.css`. Article source lives in `vignettes/articles/`; the page
map and custom layout live in `sections.json` and `render.py`. The custom
renderer reads the current checkout's pkgdown pages so reference content stays
connected to package help.

## Writing metric chapters

Edit the Markdown under `tools/site/metrics/`. Each level-one heading gives
the exported name followed by keys from `sources.json`. The four level-two
headings correspond to the formula, interpretation, computation and history.
Use a blockquote for a worked example with the initial lab values. Link to
other metrics by filename. Pandoc renders the equations as offline MathML.

The Python step inserts the same chapters into native reference HTML, themed
pages and the one-file preview. Run it again after any pkgdown rebuild.
The package help files and metric code are separate from these site chapters.
The "Source code" links point to the commit in `SOURCE` at the top of
`metric_notes.py`. When the implementation changes, update that commit, then check
the chapters, the lab and the performance article against the new code.

An entry in `sections.json` with `topic_only` is listed under its aliases and not
under its topic name. Use it for help pages such as `threshold_diagnostics`, which
document several functions and aren't functions themselves.

## Updating the AUC benchmark

The performance article renders all 48 comparisons offline from
`tools/site/mm-03-summary.tsv`, a verbatim copy of
[the MM-03 summary](https://github.com/JackStat/ModelMetrics/blob/bac3af098a0210874b01d9a8f2c25f320cb83dc4/tools/mm-03/evidence/summary.tsv).
The article uses `rprojroot` to locate `auc_benchmarks.R` during knitting.
The default view works without JavaScript. The controls in `pkgdown/extra.js`
switch between the other recorded runs.

Keep this snapshot as the 1.x baseline. For a new comparison, pin the build
and evidence revision, verify agreement with the reference, and identify
whether the timing includes public input checks. Report the hardware, actual
thread count and memory measurement method with each run. Keep results for
a released function separate from measurements of the prototype.

## Reproducing the Classics

The dataset help in `R/classics.R` describes the source tables and derived
subsets. The release archive includes the nine compressed R data frames.
Only maintainers rebuilding them with `Rscript --vanilla data-raw/classics.R`
need Mcomp 2.8 and pROC 1.19.0.1. Set `MCOMP_SOURCE` to the unpacked Mcomp
2.8 source directory to use the original .rda files without installing Mcomp.

Run the package tests against an install of this checkout. The historical
checks live in `tests/testthat/test-classics.R`. All nine articles
run against those same installed datasets at knit time. The seven newer
examples use `tools/site/classic_view.R` to embed data with jsonlite and
htmltools. The controls in `pkgdown/extra.js` can then run offline. Never substitute the system
package solely on a version match, since older builds can share the version.
Add future datasets to the Example data lists in `_pkgdown.yml` and
`sections.json`. Link the paper and distinguish reported values from fresh
calculations on a subset.

The CI preview also uses Node.js to check the M3 study. Run
`Rscript --vanilla tools/ci/preview.R` after `tools/ci/build.R` to verify the
rendered payload. The check compares the displayed errors and winner for
each of the 3,003 series, including small errors hidden by ordinary rounding.

The same preview compares ten decision labs with the installed package on
six examples. They cover equality at the cutoff, single-class outcomes,
empty prediction groups and the difference between zero and undefined F scores.
