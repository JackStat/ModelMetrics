# Run from the package root after installing the corresponding package build.
options(warn = 1, pkgdown.internet = FALSE)
stopifnot(as.character(packageVersion("ModelMetrics")) ==
          read.dcf("DESCRIPTION")[1, "Version"])
pkgdown::build_site(preview = FALSE, install = FALSE, new_process = FALSE,
                    examples = TRUE, lazy = FALSE)
