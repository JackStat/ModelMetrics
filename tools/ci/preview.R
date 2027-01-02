# Render examples against the installed archive, not a system copy or load_all().
lib <- normalizePath("artifacts/library", mustWork = TRUE)
.libPaths(c(lib, .libPaths()))
stopifnot(normalizePath(find.package("ModelMetrics")) == file.path(lib, "ModelMetrics"))
pkgdown::build_site(install = FALSE, new_process = FALSE, preview = FALSE, examples = TRUE)
page <- xml2::read_html("docs/reference/ce.html")
output <- xml2::xml_text(xml2::xml_find_all(page, "//pre"))
if (!any(grepl("[1] 0.25", output, fixed = TRUE))) stop("Missing rendered CE result")
cat("Rendered reference/ce.html with classification error 0.25\n")

# Check the actual payload emitted by knitr, including rows where two decimal
# places would hide a nonzero error or make different forecasts look tied.
m3 <- xml2::read_html("docs/articles/m3-2000.html")
widget <- xml2::xml_find_all(m3, "//*[@data-classic='forecast']")
stopifnot(length(widget) == 1L)
payload <- xml2::xml_attr(widget, "data-values")
stopifnot(!is.na(payload), nzchar(payload))
if (system2("node", "tools/site/check-forecast.js", input = payload) != 0L)
  stop("M3 forecast comparison failed")

# Compare lab calculations with the installed package on the same integer scores.
rows <- system2("node", "tools/site/check-decisions.js", stdout = TRUE)
stopifnot(is.null(attr(rows, "status")), length(rows) == 6L)
for (row in rows) {
  lab <- jsonlite::fromJSON(row)
  stopifnot(length(lab$values) == 10L)
  for (metric in names(lab$values)) {
    args <- list(lab$y, lab$p / 100, cutoff = lab$cut / 100)
    if (metric == "fScore") args$beta <- lab$beta
    if (metric == "ce") args$type <- "probability"
    result <- suppressWarnings(do.call(getExportedValue("ModelMetrics", metric), args))
    shown <- lab$values[[metric]]
    if (is.null(shown)) shown <- NA_real_
    if (!isTRUE(all.equal(as.numeric(result), shown, tolerance = 1e-12)))
      stop("Lab and R disagree for ", metric, " on ", row)
  }
}
cat("Verified 60 decision lab results against the installed package.\n")

methods <- xml2::read_html("docs/reference/fitted_metrics.html")
classes <- xml2::xml_text(xml2::xml_find_all(methods, "//table//tr/*[1]"))
stopifnot(setequal(trimws(classes), c("Class", "glm", "lm", "gbm", "glmerMod", "randomForest", "rpart")))
for (name in c("auc", "brier", "ce", "gini", "logLoss", "mae", "mse", "msle", "rmse", "rmsle")) {
  page <- xml2::read_html(paste0("docs/reference/", name, ".html"))
  if (!length(xml2::xml_find_all(page, "//a[@href='fitted_metrics.html']")))
    stop("Missing fitted method table link in ", name)
}
example <- xml2::xml_text(xml2::xml_find_all(methods, "//pre"))
stopifnot(any(grepl("[1] 0.1875", example, fixed = TRUE)))
cat("Rendered fitted model table, ten help links and Brier example 0.1875\n")

rows <- system2("node", "tools/mm-13/lab.js", stdout = TRUE)
stopifnot(is.null(attr(rows, "status")), length(rows) == 6L)
for (row in rows) {
  lab <- jsonlite::fromJSON(row)
  shown <- if (is.null(lab$value)) NA_real_ else lab$value
  observed <- suppressWarnings(ModelMetrics::gini(lab$y, lab$p / 100))
  stopifnot(isTRUE(all.equal(shown, observed, tolerance = 1e-12)))
}
cat("Verified six Gini lab examples and complete tie blocks against the installed package.\n")

curves <- xml2::read_html("docs/reference/ranking_curves.html")
examples <- xml2::xml_text(xml2::xml_find_all(curves, "//pre"))
for (value in c("0.8333333", "0.7916667", "0.375"))
  if (!any(grepl(paste("[1]", value), examples, fixed = TRUE)))
    stop("Missing rendered ranking curve example for ", value)
cat("Verified average precision, trapezoidal PR area and raw partial ROC area.\n")

gains <- xml2::read_html("docs/reference/gains_table.html")
examples <- xml2::xml_text(xml2::xml_find_all(gains, "//pre"))
if (!any(grepl("[1] 1.3125", examples, fixed = TRUE)))
  stop("Missing rendered lift at the third score group")
cat("Verified cumulative lift at the tied-score example.\n")

multiclass <- xml2::read_html("docs/reference/mauc.html")
examples <- xml2::xml_text(xml2::xml_find_all(multiclass, "//pre"))
if (!any(grepl("[1] 0.625", examples, fixed = TRUE)))
  stop("Missing rendered prevalence-weighted AUC")
routing <- xml2::read_html("docs/articles/routing.html")
if (!any(grepl("0.90625", xml2::xml_text(xml2::xml_find_all(routing, "//pre")), fixed = TRUE)))
  stop("Missing weighted routing example")
cat("Verified multiclass prevalence averaging and the weighted routing example.\n")

combined <- xml2::read_html("docs/reference/modelMetrics.html")
examples <- paste(xml2::xml_text(xml2::xml_find_all(combined, "//pre")), collapse = "\n")
if (!grepl("0.875", examples, fixed = TRUE) || !grepl("zero_denominator", examples, fixed = TRUE))
  stop("Missing rendered combined report")
if (!grepl("0.9166667", examples, fixed = TRUE) || !grepl("n_retained weight_sum  auc", examples, fixed = TRUE))
  stop("Missing rendered multiclass report")
if (!grepl("1    pooled 0.75", examples, fixed = TRUE)) stop("Missing rendered grouped report")
cat("Verified the combined reports and their undefined-metric reason.\n")

calibration <- xml2::read_html("docs/reference/calibration_table.html")
examples <- paste(xml2::xml_text(xml2::xml_find_all(calibration, "//pre")), collapse = "\n")
if (!grepl("[1] 0.35", examples, fixed = TRUE) || !grepl("[1] 0.9090909", examples, fixed = TRUE))
  stop("Missing rendered calibration error or observed-to-expected ratio")
cat("Verified the calibration example.\n")
