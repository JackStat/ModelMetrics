# From the repository root, after tools/ci/build.R and tools/ci/preview.R.
lib <- normalizePath("artifacts/library", mustWork = TRUE)
.libPaths(c(lib, .libPaths()))
repo <- "https://github.com/JackStat/ModelMetrics"
tracker <- paste0(repo, "/issues")
cran <- "https://cran.r-project.org/package=ModelMetrics"
desc <- packageDescription("ModelMetrics", lib.loc = lib)
stopifnot(identical(desc$URL, repo), identical(desc$BugReports, tracker),
          identical(maintainer("ModelMetrics"), desc$Maintainer),
          grepl("^Tyler Hunt <[^@ ]+@[^ ]+>$", desc$Maintainer))
cat("Installed ModelMetrics", desc$Version, "has the repository, tracker and maintainer.\n")

archive <- file.path("artifacts", readLines("artifacts/archive.txt"))
stopifnot(!any(grepl("^ModelMetrics/(tools/|[.]github/)", untar(archive, list = TRUE))))
for (file in c("README.md", "pkgdown/index.md")) {
  source <- readLines(file, warn = FALSE)
  for (url in c(tracker, cran)) stopifnot(any(grepl(paste0("](", url, ")"), source, fixed = TRUE)))
  stopifnot(any(grepl('maintainer("ModelMetrics")', source, fixed = TRUE)))
}
page <- xml2::read_html("docs/index.html")
links <- xml2::xml_attr(xml2::xml_find_all(page, "//a[@href]"), "href")
stopifnot(all(c(tracker, cran) %in% links),
          grepl('maintainer("ModelMetrics")', xml2::xml_text(page), fixed = TRUE))
cat("README and rendered home page include CRAN, the issue tracker and private contact instructions.\n")
cat("The source archive excludes internal triage and GitHub templates.\n")
