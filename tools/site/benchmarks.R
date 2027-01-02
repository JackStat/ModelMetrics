# Render the MM-25 results at build time, including a no-JS default.
timings <- read.delim(rprojroot::find_package_root_file(
  "tools", "mm-25", "evidence", "m1-max", "summary.tsv"
), quote = "", stringsAsFactors = FALSE)
timings <- timings[timings$threads == "one", ]
builds <- c(cran = "CRAN 1.2.2.2", github = "GitHub 1.2.3")
sizes <- c("1000000" = "1,000,000", "100000" = "100,000", "10000" = "10,000", "1000" = "1,000")
views <- list(
  auc = list("AUC", c(auc_uniform = "Continuous scores", auc_skewed = "Very uneven scores",
                      auc_four_decimals = "Four decimal places", auc_integers = "Whole numbers 0–1000")),
  cutoff = list("Rates at a cutoff", c(confusionMatrix = "confusionMatrix()", recall = "recall()",
                                      f1Score = "f1Score()", kappa = "kappa()")),
  loss = list("Losses", c(brier = "brier()", logLoss = "logLoss()", rmse = "rmse()", msle = "msle()")),
  classes = list("Several classes", c(mauc_2_classes = "mauc(), two classes", mauc_10_classes = "mauc(), ten classes",
                                      mlogLoss_2_classes = "mlogLoss(), two classes",
                                      mlogLoss_10_classes = "mlogLoss(), ten classes")))
stopifnot(all(timings$candidate == "agrees"), all(timings$trials == 9L))

control <- function(name, label, choices) {
  cat(sprintf('<label>%s<select name="%s">', label, name))
  cat(sprintf('<option value="%s">%s</option>', names(choices), choices), sep = "")
  cat('</select></label>')
}
bar <- function(label, median, iqr, limit) {
  digits <- if (median < 1) 3 else 2
  cat(sprintf(paste0('<div class="mm-time"><span>%s</span>',
                     '<span aria-hidden="true"><i style="width:%.4f%%"></i></span>',
                     '<b>%.*f ms</b><span class="mm-iqr">IQR %.3f ms</span></div>'),
              label, 100 * median / limit, digits, median, iqr))
}
cat('<div class="mm-bench"><div class="mm-filters" hidden>')
control("build", "Compared with", builds)
control("rows", "Rows", sizes)
control("view", "Metrics", vapply(views, `[[`, "", 1L))
cat('</div><div aria-live="polite" aria-atomic="true">')
for (b in names(builds)) for (n in names(sizes)) for (v in names(views)) {
  cases <- views[[v]][[2L]]
  rows <- timings[timings$rows == as.numeric(n), ]
  rows <- rows[match(names(cases), rows$case), ]
  old <- rows[[paste0(b, "_ms")]]
  stopifnot(!anyNA(old), old > 0, rows$candidate_ms > 0)
  limit <- max(old, rows$candidate_ms)
  key <- paste(b, n, v, sep = "-")
  hidden <- if (key == "cran-1000000-auc") "" else " hidden"
  cat(sprintf('<div data-run="%s"%s>', key, hidden))
  cat(sprintf('<div class="mm-run">%s · %s rows · 1 thread</div>', builds[b], sizes[n]))
  for (i in seq_along(cases)) {
    times <- old[i] / rows$candidate_ms[i]
    cat(sprintf('<div class="mm-pair"><div><strong>%s</strong><b>%s×</b></div>', cases[i],
                sprintf(if (times < 10) "%.2f" else "%.1f", times)))
    bar(if (b == "cran") "1.2.2.2" else "1.2.3", old[i], rows[[paste0(b, "_iqr")]][i], limit)
    bar("2.0", rows$candidate_ms[i], rows$candidate_iqr[i], limit)
    cat('</div>')
  }
  cat('</div>')
}
cat('</div><div class="mm-scale">Median time per call · Shorter bars are faster. ',
    'All four pairs share a zero baseline and scale within this view. ',
    'IQR shows the spread of the middle 50% of timings.</div></div>\n', sep = "")
