# Read the public OpenVal package tables. Never infer reassessment or approval.
.libPaths(c("tools/ci/.local/library", .libPaths()))
library(xml2)
url <- "https://www.atorusresearch.com/openval/openval-packages/"

read_listings <- function(input) {
  doc <- read_html(input, options = c("NONET", "NOERROR", "NOWARNING"))
  tables <- xml_find_all(doc, "//table[.//th[normalize-space(.)='Package Name' or normalize-space(.)='Release']]")
  labels <- trimws(xml_text(xml_find_first(tables, "ancestor::div[./div/button][1]/div/button")))
  if (anyNA(labels) || anyDuplicated(labels)) stop("Missing or duplicate section title")

  rows <- function(label, fields) {
    if (!label %in% labels) stop("Missing table for ", label)
    table <- tables[[match(label, labels)]]
    if (!identical(trimws(xml_text(xml_find_all(table, "./thead/tr/th"))), fields))
      stop("Missing or changed table for ", label)
    body <- xml_find_all(table, "./tbody/tr")
    cells <- xml_find_all(body, "./td")
    if (!length(body) || any(xml_length(body) != length(fields)) ||
        length(cells) != length(body) * length(fields))
      stop("Empty or incomplete table for ", label)
    values <- matrix(trimws(xml_text(cells)), nrow = length(body), byrow = TRUE)
    if (any(!nzchar(values[, 1])) ||
        anyDuplicated(values[, 1]) || any(!nzchar(values[, ncol(values)])))
      stop("Missing or duplicate data for ", label)
    values
  }

  calendar <- rows("OpenVal Release Calendar", c("Release", "Package Request Cutoff", "Release Date"))
  future <- "Future OpenVal Packages"
  plans <- rows(future, c("Package Name", "Planned Release"))
  editions <- setdiff(labels, c(future, "OpenVal Release Calendar"))
  if (!length(editions) || !all(editions %in% calendar[, 1]))
    stop("Cannot reconcile released tables with the calendar")

  observe <- function(kind, edition, count, version = "") {
    index <- match(edition, calendar[, 1])
    if (is.na(index) && !edition %in% c("TBD", "absent")) stop("Unknown edition ", edition)
    data.frame(section = kind, edition = edition, rows = count, version = version,
               cutoff = calendar[index, 2], release = calendar[index, 3])
  }
  checked <- lapply(sort(editions), function(id) {
    packages <- rows(id, c("Package Name", "Version"))
    hit <- packages[, 1] == "ModelMetrics"
    observe("released", id, nrow(packages), if (any(hit)) packages[hit, 2] else "")
  })
  hit <- plans[, 1] == "ModelMetrics"
  planned <- observe("future", if (any(hit)) plans[hit, 2] else "absent", nrow(plans))
  rbind(do.call(rbind, checked), planned)
}

main <- function(args) {
  if (length(args) > 1L) stop("Supply at most one saved package page")
  if (!length(args)) {
    path <- tempfile(fileext = ".html")
    on.exit(unlink(path))
    download.file(url, path, mode = "wb", quiet = TRUE, method = "libcurl")
  } else path <- args[1]
  current <- read_listings(path)
  directory <- dirname(sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)))
  previous <- readLines(file.path(directory, "evidence/listings.tsv"))
  report <- capture.output(write.table(current, sep = "\t", quote = FALSE, row.names = FALSE))
  writeLines(report)
  if (!identical(report, previous)) {
    message("Listing or calendar changed. Inspect the source before updating the record.")
    quit(status = 2L)
  }
}

if (sys.nframe() == 0L) main(commandArgs(TRUE))
