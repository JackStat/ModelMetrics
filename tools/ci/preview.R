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
