# Render examples against the installed archive, not a system copy or load_all().
lib <- normalizePath("artifacts/library", mustWork = TRUE)
.libPaths(c(lib, .libPaths()))
stopifnot(normalizePath(find.package("ModelMetrics")) == file.path(lib, "ModelMetrics"))
pkgdown::build_site(install = FALSE, new_process = FALSE, preview = FALSE, examples = TRUE)
page <- xml2::read_html("docs/reference/ce.html")
output <- xml2::xml_text(xml2::xml_find_all(page, "//pre"))
if (!any(grepl("[1] 0.25", output, fixed = TRUE))) stop("Missing rendered CE result")
cat("Rendered reference/ce.html with classification error 0.25\n")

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
