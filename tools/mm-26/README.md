# MM-26 · Complete the reference and the migration guide

[Moving from 1.x to 2.0](../../vignettes/articles/migration.Rmd) · [Help and example check](verify.R) ·
[Page and link check](pages.py) · [Results from 1.2.2.2](evidence/old.tsv) · [Checks](evidence.txt)

Every function now has its formula, parameters, return value, examples and
sources in the help. A new article shows the old and the new result for each
change from 1.x. It builds on MM-25 and changes no results.

## Help

There are 37 topics for 40 exported names, and each has an alias that leads to it.

| Part | Where |
|:---|:---|
| Formula | All 25 metric topics. `fitted_metrics` and `modelMetrics` link to them instead |
| Sources | The same 25, with a link for each paper. Datasets name theirs under Source |
| Examples | All 37, and 69 results have the expected number next to the call |
| Edge cases | Ties, one class, empty data, zero weights and missing values, under Value or Details |
| Fitted models | `fitted_metrics` has the models, the metrics for each and what is scored |

`testDF` had no description. It now lists its columns and says that the script
that made it in 2016 wasn't kept.

An example comment such as `# 3 of 4 pairs, 0.75` is checked against the result.
The ticket's fixtures are in the help for `auc`, `gini`, `ranking_curves`
(`all_tied`), `mauc`, `mlogLoss` (`named_classes`) and `calibration_table` (`bins`).

## Migration guide

[changes.R](changes.R) has 39 calls in 11 sections. The article runs them in the
installed package and takes the old results from [old.tsv](evidence/old.tsv), so
the new numbers can't go stale. The build stops if a call gives the same result in
both versions. Old fitted results for other models come from [MM-46](../mm-46/README.md).

To record the old results again:

```sh
sh tools/mm-25/setup.sh artifacts/baselines
Rscript --vanilla tools/mm-26/old.R artifacts/baselines/cran tools/mm-26/evidence/old.tsv
```

## Site

- **Equations in help pages appeared as TeX code**, for example on the page for
  `gains_table()`. They are MathML now, which needs no script and works offline.
- **Formulas and sources appeared twice** on pages with a longer chapter. The site
  shows the chapter, and `?auc` in R shows the short version.
- **Tables in help pages had no header cells**, so a screen reader couldn't name
  the columns.

[pages.py](pages.py) checks both site builds, 120 pages in all: links and
anchors inside the site, one main heading, heading order, repeated ids, labels,
names of buttons and links, table headers, and equations left as TeX. It runs
in CI. `--external` requests the outside links too, which CI doesn't do because
publishers block scripts.

The outside links were requested once, with these results. Nothing is known to be broken.

| Result | Links | |
|:---|---:|:---|
| Opened | 145 | |
| Refused or held back a script | 14 | 10 are DOIs, and doi.org confirms that each is registered |
| Not found | 26 | Files that are only on `codex/` branches until 2.0 is merged |
| No answer | 1 | `nlp.stanford.edu`, which reset the connection twice |

## Still open

- An independent statistical review of the formulas. The sources are linked and
  the examples are checked, but nobody else has signed off on them.
- The metric selection guide and the core articles are MM-27.

## Reproduce

```sh
Rscript --vanilla tools/ci/build.R
Rscript --vanilla tools/mm-26/verify.R
Rscript --vanilla tools/ci/preview.R
python3 tools/site/render.py
python3 tools/mm-26/pages.py --external
```
