# Run from the root after tools/ci/build.R. Do not use the system package.
lib <- normalizePath("artifacts/library", mustWork = TRUE)
ns <- loadNamespace("ModelMetrics", lib.loc = lib)
stopifnot(normalizePath(getNamespaceInfo(ns, "path")) == file.path(lib, "ModelMetrics"))
baseline <- jsonlite::read_json("tools/mm-01/evidence/github-1.2.3/api.json")
added <- c("somers_d", "ranking_curves", "gains_table", "calibration_table", "accuracy", "balancedAccuracy",
           "fpr", "fnr", "youdenJ", "jaccard", "lrPlus", "lrMinus", "diagnosticOdds", "modelMetrics", "binaryMetrics")
stopifnot(setequal(c(names(baseline$exports), added), getNamespaceExports(ns)))
registered <- getNamespaceInfo(ns, "S3methods")
stopifnot(all(names(baseline$s3) %in% registered[, 3]))
for (name in c(names(baseline$exports), names(baseline$s3))) {
  spec <- if (name %in% names(baseline$exports)) baseline$exports[[name]] else baseline$s3[[name]]
  # Inspect the recorded formal arguments without evaluating any recorded code.
  old <- parse(text = paste(spec$formals, "NULL"))[[1L]][[2L]]
  now <- formals(get(name, envir = ns, inherits = FALSE))
  if (!identical(as.list(old), as.list(now)[seq_along(old)]))
    stop("Changed positional argument or default in ", name)
  if (length(now) > length(old) && !"..." %in% names(old))
    stopifnot(names(now)[length(old) + 1L] == "...")
}
cat(length(baseline$exports), "original exports and", length(baseline$s3),
    "existing S3 methods retained their positional arguments and defaults.\n")

# Use complete.cases and direct decisions independently of the package mask.
source("tests/testthat/helper-thresholds.R")
sweep <- get(".threshold_sweep", ns)
set.seed(5050)
checked <- 0L
for (trial in seq_len(100)) {
  n <- sample(5:150, 1)
  draw <- function(x) sample(x, n, replace = TRUE)
  event <- if (trial %% 2) "yes" else "no"
  y <- factor(draw(c("no", "yes", NA)), levels = c("yes", "no"))
  s <- draw(c(0, .25, .5, .75, 1, NaN))
  w <- draw(c(0, 1, 2, 3, NA))
  group <- data.frame(site = draw(c("b", "a", NA)), fold = draw(c(1:3, NA)))
  before <- serialize(list(y, s, w, group), NULL)
  z <- sweep(y, s, .5, w, group, event = event, type = "probability", na_rm = TRUE)
  stopifnot(identical(before, serialize(list(y, s, w, group), NULL)))
  keys <- complete.cases(group)
  stopifnot(z$missing_keys == sum(!keys), identical(z$keys, unique(group[keys, , drop = FALSE])))
  for (i in seq_len(nrow(z$keys))) {
    rows <- keys & group$site == z$keys$site[i] & group$fold == z$keys$fold[i]
    use <- rows & complete.cases(y, s, w)
    expected <- direct_counts(y[use] == event, s[use], .5, w[use])
    got <- unlist(z$thresholds[i, names(expected)])
    stopifnot(z$groups$n_input[i] == sum(rows), z$groups$n_retained[i] == sum(use),
              z$groups$n_dropped[i] == sum(rows & !use), z$groups$weight_sum[i] == sum(w[use]),
              identical(unname(got), unname(expected)))
    checked <- checked + 1L
  }
}
cat(checked, "groups matched independent omission, mass and cell counts in 100 trials.\n")
