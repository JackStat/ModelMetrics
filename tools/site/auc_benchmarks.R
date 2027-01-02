# Render the pinned MM-03 results at build time, including a no-JS default.
timings <- read.delim(rprojroot::find_package_root_file(
  "tools", "site", "mm-03-summary.tsv"
), stringsAsFactors = FALSE)
builds <- c(cran = "CRAN 1.2.2.2", github = "GitHub 1.2.3")
sizes <- c("1000000" = "1,000,000", "100000" = "100,000", "5000000" = "5,000,000")
modes <- c(default = "Default", one = "Explicit single thread")
scores <- c(continuous = "Continuous", skewed = "Skewed",
            probability_4dp = "Four decimal places", integer_0_1000 = "Whole numbers 0–1000")
stopifnot(nrow(timings) == 48L, all(timings$threads == 1),
          all(timings$prototype_median_ms > 0), all(timings$package_median_ms > 0))

control <- function(name, label, choices) {
  cat(sprintf('<label>%s<select name="%s">', label, name))
  cat(sprintf('<option value="%s">%s</option>', names(choices), choices), sep = "")
  cat('</select></label>')
}
bar <- function(label, median, iqr, limit) {
  cat(sprintf(paste0('<div class="mm-time"><span>%s</span>',
                     '<span aria-hidden="true"><i style="width:%.4f%%"></i></span>',
                     '<b>%.2f ms</b><span class="mm-iqr">IQR %.3f ms</span></div>'),
              label, 100 * median / limit, median, iqr))
}
cat('<div class="mm-bench"><div class="mm-filters" hidden>')
control("build", "Installed build", builds)
control("rows", "Rows", sizes)
control("mode", "Thread setting", modes)
cat('</div><div aria-live="polite" aria-atomic="true">')
for (b in names(builds)) for (n in names(sizes)) for (m in names(modes)) {
  rows <- timings[timings$build == b & timings$n == as.numeric(n) & timings$mode == m, ]
  stopifnot(nrow(rows) == 4L, setequal(rows$workload, names(scores)))
  limit <- max(rows$package_median_ms, rows$prototype_median_ms)
  key <- paste(b, n, m, sep = "-")
  hidden <- if (key == "cran-1000000-default") "" else " hidden"
  cat(sprintf('<div data-run="%s"%s>', key, hidden))
  cat(sprintf('<div class="mm-run">%s · %s rows · %s · 1 thread</div>',
              builds[b], sizes[n], modes[m]))
  for (i in seq_len(nrow(rows))) {
    row <- rows[i, ]
    cat(sprintf('<div class="mm-pair"><div><strong>%s</strong><b>%.2f×</b></div>',
                scores[row$workload], row$package_over_prototype))
    bar("Installed", row$package_median_ms, row$package_iqr_ms, limit)
    bar("Prototype", row$prototype_median_ms, row$prototype_iqr_ms, limit)
    cat('</div>')
  }
  cat('</div>')
}
cat('</div><div class="mm-scale">Median time per call · Shorter bars are faster. ',
    'All four pairs share a zero baseline and scale within this view. ',
    'IQR shows the spread of the middle 50% of timings.</div></div>\n', sep = "")
