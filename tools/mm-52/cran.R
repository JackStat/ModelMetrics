# Read-only CRAN monitor. Run from the repository root. No credentials required.
.libPaths(c("tools/ci/.local/library", .libPaths()))
url <- "https://cran.r-project.org/web/checks/check_results_ModelMetrics.html"

parse_checks <- function(path) {
  page <- xml2::read_html(path, options = c("NONET", "NOERROR", "NOWARNING"))
  text <- function(nodes) trimws(gsub("[[:space:]]+", " ", xml2::xml_text(nodes)))
  title <- text(xml2::xml_find_all(page, "//h2"))
  if (!"CRAN Package Check Results for Package ModelMetrics" %in% title)
    stop("Expected the ModelMetrics check page")
  stamp <- text(xml2::xml_find_all(page, "//p[starts-with(normalize-space(.),'Last updated on')]"))
  if (length(stamp) != 1L ||
      !grepl("^Last updated on [0-9]{4}-[0-9]{2}-[0-9]{2} [0-9]{2}:[0-9]{2}:[0-9]{2} ", stamp))
    stop("Missing or unrecognized update timestamp")
  header <- text(xml2::xml_find_all(page, "//table[1]//th"))
  fields <- c("Flavor", "Version", "Status", "Flags")
  index <- match(fields, header)
  if (anyNA(index) || anyDuplicated(header)) stop("Unrecognized CRAN table headings")
  rows <- xml2::xml_find_all(page, "//table[1]//tr[td]")
  if (!length(rows)) stop("Empty CRAN check table")
  result <- t(vapply(rows, function(row) {
    cells <- text(xml2::xml_find_all(row, "./td"))
    if (length(cells) != length(header)) stop("Incomplete CRAN check row")
    cells[index]
  }, character(length(fields))))
  colnames(result) <- fields
  result <- as.data.frame(result, stringsAsFactors = FALSE)
  if (any(!nzchar(as.matrix(result[1:3]))) || anyDuplicated(result$Flavor))
    stop("Blank field or duplicate flavor")
  result$Flags[result$Flags == ""] <- "-"
  details <- text(xml2::xml_find_all(page, "//h3[normalize-space(.)='Check Details']/following-sibling::p"))
  list(stamp = stamp, rows = result, details = details)
}

review <- function(current, previous, known_details) {
  rows <- current$rows
  key <- function(x) paste(x$Flavor, x$Version, x$Status, x$Flags)
  diff <- c(paste0("- ", setdiff(key(previous), key(rows)), recycle0 = TRUE),
            paste0("+ ", setdiff(key(rows), key(previous)), recycle0 = TRUE))
  if (!identical(sort(current$details), sort(known_details)))
    diff <- c(diff, "Check details changed. Review CRAN's full report.")
  if (any(!rows$Status %in% c("OK", "NOTE")))
    diff <- c(diff, "A warning, failure or unfamiliar status requires review.")
  diff
}

main <- function(args) {
  if (length(args) > 1L) stop("Supply at most one saved check page")
  if (!length(args)) {
    path <- tempfile(fileext = ".html")
    on.exit(unlink(path))
    download.file(url, path, mode = "wb", quiet = TRUE, method = "libcurl")
  } else path <- args[1]
  current <- parse_checks(path)
  directory <- dirname(sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)))
  previous <- read.delim(file.path(directory, "evidence/cran.tsv"), colClasses = "character")
  details <- readLines(file.path(directory, "evidence/details.txt"), warn = FALSE)
  changes <- review(current, previous, details)
  cat(current$stamp, "\n")
  print(table(current$rows$Version, current$rows$Status))
  writeLines(current$details)
  if (length(changes)) {
    writeLines(changes)
    quit(status = 2L)
  }
  cat("No changes against the reviewed snapshot. Check freshness before recording the review.\n")
}
if (sys.nframe() == 0L) main(commandArgs(TRUE))
