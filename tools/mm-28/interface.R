# Compare the exported names, arguments and methods of two or more installed builds.
# Usage: Rscript tools/mm-28/interface.R CRAN_LIB GITHUB_LIB CANDIDATE_LIB OUT.tsv
a <- commandArgs(TRUE)
read <- function(lib) {
  code <- 'lib <- commandArgs(TRUE)[1L]; ns <- loadNamespace("ModelMetrics", lib.loc = lib)
  m <- getNamespaceInfo(ns, "S3methods"); e <- sort(getNamespaceExports(ns))
  show <- function(f) { x <- formals(f); paste(ifelse(vapply(x, function(v) identical(v, quote(expr = )), NA), names(x),
    paste(names(x), "=", vapply(x, function(v) paste(deparse(v), collapse = ""), ""))), collapse = ", ") }
  d <- rbind(data.frame(kind = "export", name = e, arguments = vapply(e, function(n) show(getExportedValue(ns, n)), "")),
    data.frame(kind = "method", name = paste(m[, 1], m[, 2], sep = "."), arguments = vapply(m[, 3], function(n) show(get(n, ns)), "")))
  write.table(d, stdout(), sep = "\t", quote = FALSE, row.names = FALSE)'
  file <- tempfile(fileext = ".R")
  writeLines(code, file)
  out <- system2("Rscript", c("--vanilla", file, shQuote(normalizePath(lib))), stdout = TRUE)
  stopifnot(is.null(attr(out, "status")))
  read.delim(text = out, quote = "", stringsAsFactors = FALSE)
}
builds <- lapply(a[1:3], read)
keys <- unique(do.call(rbind, lapply(builds, `[`, c("kind", "name"))))
keys <- keys[order(keys$kind, tolower(keys$name)), ]
get_arguments <- function(b) b$arguments[match(paste(keys$kind, keys$name), paste(b$kind, b$name))]
map <- cbind(keys, setNames(as.data.frame(lapply(builds, get_arguments)), c("cran", "github", "candidate")))
split_args <- function(x) trimws(strsplit(x, ", (?![^()]*\\))", perl = TRUE)[[1L]])
map$change <- mapply(function(cran, github, new) {
  old <- if (is.na(cran)) github else cran
  if (is.na(new)) return("removed")
  if (is.na(old)) return("added")
  before <- split_args(old)
  after <- split_args(new)
  if (identical(before, after)) return("same")
  # The old arguments keep their position, name and default if they start the new list.
  named <- setdiff(before, "...")
  if (identical(head(after, length(named)), named)) "same positions, more arguments" else "changed"
}, map$cran, map$github, map$candidate)
write.table(map, a[4], sep = "\t", quote = FALSE, row.names = FALSE, na = "")
print(table(map$kind, map$change))
print(map[map$change %in% c("changed", "removed"), c("name", "cran", "github", "candidate")], row.names = FALSE, right = FALSE)
