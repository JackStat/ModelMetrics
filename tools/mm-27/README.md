# MM-27 · Publish the getting-started guide and metric selector

[Getting started](../../vignettes/articles/start.Rmd) · [Which metric should I use?](../../vignettes/articles/choosing.Rmd) ·
[What AUC counts](../../vignettes/articles/auc-pairs.Rmd) · [Ranking and probability](../../vignettes/articles/calibration.Rmd) ·
[Rare events](../../vignettes/articles/rare-events.Rmd) · [Checks](verify.R) · [Results](evidence.txt)

A new getting-started guide, a table of every metric with filters, three more
articles and a demo where you change four probabilities. The home page links to
all of them. It builds on MM-26 and changes no package code.

## Articles

| Article | What it shows |
|:---|:---|
| Getting started | A logistic regression on 800 made-up orders, scored on another 400. Event, cutoff, one report, one row per group |
| Which metric should I use? | Three questions, then all 40 functions in 31 rows: what each tells you, what to give it, the best value and one thing to watch for |
| What AUC counts | The `tie` fixture, pair by pair, and why a tie counts half |
| A good ranking isn’t a good probability | The `article_a` and `article_b` fixtures, the demo, and a correction fitted on separate data |
| Why accuracy misleads on rare events | A fraud model with an accuracy of 97.6% next to a rule that never flags anything, with 99% |

The data are made up, and the code sets the seed.

## Interactive parts and their static versions

| Part | Without JavaScript |
|:---|:---|
| Filters for the table of metrics | The full table |
| Probability demo | A table of both models with each metric |
| ROC curve on the home page | A table with five cutoffs. It was empty before |
| Panels on reference pages | The R example on the same page |
| Panels in the industry articles and the Classics | The results are in the text and the R output above them |

## Checks

[verify.R](verify.R) runs in CI with the installed package.

- The code of each article runs in a new R session. Hidden checks compare the
  results with the numbers in the text.
- The table of metrics lists each exported function once. Its cutoff, input and
  best value are compared with what the function does.
- The demo gives the same answers as R on 1,002 cases, including ties, scores on
  the cutoff and cases where nothing is flagged. The filters are checked on all 300
  combinations.
- The home page table matches the package.

Eighteen mistakes were put into the code, the articles and the tables, one at a
time. All of them were reported.

Both site builds pass the page check from [MM-26](../mm-26/README.md). It now also
reports an interactive panel with nothing inside. All 63 themed pages fit a screen
375 pixels wide. The sliders work from the keyboard and have a name and a value
for screen readers. No screen reader or real phone was used.

## Still open

- An independent statistical review, which covers these articles too.
- The guide installs 2.0 from `codex/integration`. Change it to
  `install.packages()` when 2.0 is on CRAN.
- Links to source files on GitHub work once 2.0 is on the default branch.
- `vignette()` in R doesn't show the articles. They are only on the site, so that
  the package stays small.

## Reproduce

```sh
Rscript --vanilla tools/ci/build.R
Rscript --vanilla tools/mm-27/verify.R
Rscript --vanilla tools/ci/preview.R
python3 tools/site/render.py
python3 tools/mm-26/pages.py --external
```
