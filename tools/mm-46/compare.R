# Assess reproduction separately from whether the installed methods are correct.
out <- commandArgs(TRUE)[1]
builds <- c("cran-1.2.2.2", "github-1.2.3")
read_build <- function(build) {
  result <- jsonlite::read_json(file.path(out, build, "results.json"), simplifyVector = TRUE)
  stopifnot(result$build == build)
  result
}
reports <- lapply(builds, read_build)
compare_case <- function(x) {
  if (!is.numeric(x$fitted$value) || !isTRUE(x$labels_match)) return("blocked")
  if (x$fitted_match) "matches" else "differs"
}
summarize <- function(report) {
  x <- report$cases
  # Hand calculation for the two equal-sized GLM groups.
  stopifnot(identical(which(x$glm$truth != x$glm$decisions), c(4L, 5L)),
            x$glm$n == 8, x$glm$reference == .25,
            identical(x$glm$decisions, rep(0:1, each = 4)),
            all(abs(x$glm$score - rep(c(.25, .75), each = 4)) < 1e-12),
            identical(x$glm_reversed$decisions, 1L - x$glm$decisions),
            identical(x$glm_omitted$decisions, x$glm$decisions),
            all(x$glm_tied$decisions == 0),
            report$controls$higher$reference == .5,
            abs(report$controls$tie$reference - 1/3) < 1e-12)
  for (control in report$controls) {
    stopifnot(abs(control$observed$value - control$reference) <= 1e-12)
  }
  lapply(x, function(z) {
    list(errors = z$errors, n = z$n, reference = z$reference, labels = z$labels$value,
         fitted = z$fitted$value, status = compare_case(z), diagnostic = z$diagnostic)
  })
}
summary <- lapply(setNames(reports, builds), summarize)
same <- identical(reports[[1]]$cases, reports[[2]]$cases) &&
        identical(reports[[1]]$controls, reports[[2]]$controls) &&
        identical(reports[[1]]$family_checks, reports[[2]]$family_checks)
jsonlite::write_json(list(identical_observations = same, builds = summary),
                     file.path(out, "comparison.json"), auto_unbox = TRUE, pretty = TRUE, digits = NA)
for (report in reports) {
  for (x in report$cases) {
    if (!isTRUE(x$labels_match) || !is.numeric(x$fitted$value) ||
        isFALSE(x$mm01_match) || isFALSE(x$legacy_match)) {
      stop("Review unexpected output for ", report$build, " ", x$model)
    }
  }
}
if (!same) stop("Builds differ. See per-build evidence for details.")
cat("Both builds agree. Explicit labels match every independent count.\n")
