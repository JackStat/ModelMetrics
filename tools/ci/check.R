archive <- file.path("artifacts", readLines("artifacts/archive.txt"))
# CRAN's submission queue can be unavailable. Opt in at release review.
result <- rcmdcheck::rcmdcheck(
  archive, args = c("--as-cran", "--no-manual"),
  env = c("_R_CHECK_CRAN_INCOMING_REMOTE_" = Sys.getenv("_R_CHECK_CRAN_INCOMING_REMOTE_", "false")),
  check_dir = "artifacts/check", error_on = "warning"
)
# An interrupted R CMD check can produce no parsed errors or warnings.
log <- readLines("artifacts/check/ModelMetrics.Rcheck/00check.log", warn = FALSE)
if (!isTRUE(result$status == 0) || !any(grepl("^\\* DONE", log))) {
  stop("R CMD check did not finish successfully")
}
