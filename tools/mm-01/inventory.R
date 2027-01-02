# Read unfiltered source indexes, including packages unavailable on this host.
path <- ".local/PACKAGES.gz"
fields <- c("Depends", "Imports", "LinkingTo", "Suggests", "Enhances")
index <- function(file, repo) {
  con <- gzfile(file)
  on.exit(close(con))
  cbind(repo = repo, read.dcf(con, fields = c("Package", "Version", "MD5sum", "Published", fields)))
}
db <- rbind(index(path, "CRAN"), index(".local/bioc.gz", "Bioconductor"))
release <- db[db[, "Package"] == "ModelMetrics", , drop = FALSE]
stopifnot(nrow(release) == 1)
if (release[1, "Version"] == "1.2.2.2") {
  stopifnot(release[1, "MD5sum"] == unname(tools::md5sum(".local/ModelMetrics_1.2.2.2.tar.gz")))
}
matches <- lapply(fields, function(field) {
  hit <- grepl("(^|,)\\s*ModelMetrics\\s*(\\(|,|$)", db[, field], perl = TRUE)
  data.frame(package = db[hit, "Package"], version = db[hit, "Version"], repo = db[hit, "repo"],
             relationship = rep(field, sum(hit)), row.names = NULL)
})
pulls <- readLines(".local/pulls.jsonl")
info <- list(cran_index = "https://cran.r-project.org/src/contrib/PACKAGES.gz",
             cran_retrieved_utc = format(file.mtime(path), tz = "UTC", usetz = TRUE),
             cran_index_md5 = unname(tools::md5sum(path)),
             bioc_index = "https://bioconductor.org/packages/release/bioc/src/contrib/PACKAGES.gz",
             bioc_retrieved_utc = format(file.mtime(".local/bioc.gz"), tz = "UTC", usetz = TRUE),
             bioc_index_md5 = unname(tools::md5sum(".local/bioc.gz")),
             cran_release = as.list(release[1, c("Version", "MD5sum", "Published")]),
             reverse_dependencies = do.call(rbind, matches),
             github_query = "https://api.github.com/repos/JackStat/ModelMetrics/pulls?state=open&per_page=100",
             github_retrieved_utc = format(file.mtime(".local/pulls.jsonl"), tz = "UTC", usetz = TRUE),
             open_pulls = lapply(pulls, jsonlite::fromJSON))
jsonlite::write_json(info, commandArgs(TRUE)[1], auto_unbox = TRUE, pretty = TRUE)
