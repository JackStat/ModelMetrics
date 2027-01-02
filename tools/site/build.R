# Run from the package root after installing the corresponding package build.
options(warn = 1, pkgdown.internet = FALSE)
stopifnot(as.character(packageVersion("ModelMetrics")) ==
          read.dcf("DESCRIPTION")[1, "Version"])
# The development version number predates the historical datasets.
for (file in list.files("data", pattern = "[.]rda$", full.names = TRUE)) {
  source_data <- new.env(parent = emptyenv())
  name <- load(file, envir = source_data)
  installed <- new.env(parent = emptyenv())
  utils::data(list = name, package = "ModelMetrics", envir = installed)
  if (!identical(installed[[name]], source_data[[name]])) {
    stop("Reinstall this checkout before building the site. Data differ for ", name)
  }
}
pkgdown::build_site(preview = FALSE, install = FALSE, new_process = FALSE,
                    examples = TRUE, lazy = FALSE)
