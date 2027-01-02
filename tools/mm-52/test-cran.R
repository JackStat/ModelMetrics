# Offline checks with synthetic page content. Run with Rscript --vanilla.
scripts <- dirname(sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)))
source(file.path(scripts, "cran.R"))
page <- function(rows, name = "ModelMetrics", note = "", stamp = "2027-01-01 12:00:00 CET.") {
  html <- paste0("<html><body><h2>CRAN Package Check Results for Package ", name,
                 "</h2><p>Last updated on ", stamp, "</p>",
                 "<table><tr><th>Flavor</th><th>Version</th><th>Time</th>",
                 "<th>Status</th><th>Flags</th></tr>", rows, "</table>",
                 "<h3>Check Details</h3><p>", note, "</p></body></html>")
  parse_checks(charToRaw(html))
}
row <- "<tr><td>linux</td><td>1.2.2.2</td><td>1</td><td>OK</td><td></td></tr>"
original <- page(row)
changes <- function(now) review(now, original$rows, original$details)
stopifnot(length(changes(page(sub(">1<", ">2<", row)))) == 0L)
for (status in c("WARN", "ERROR", "NOTE", "UNKNOWN"))
  stopifnot(length(changes(page(sub("OK", status, row)))) > 0L)
stopifnot(length(changes(page(sub("1.2.2.2", "1.2.2.3", row, fixed = TRUE)))) == 2L)
stopifnot(length(changes(page(sub("<td></td>", "<td>flag</td>", row)))) == 2L)
two <- page(paste(row, sub("linux", "windows", row)))
stopifnot(length(changes(two)) == 1L)
stopifnot(length(review(original, two$rows, two$details)) == 1L)
with_note <- page(sub("OK", "NOTE", row), note = "A registration note")
stopifnot(identical(with_note$details, "A registration note"),
          length(review(with_note, with_note$rows, with_note$details)) == 0L,
          length(review(with_note, with_note$rows, "a previous note")) == 1L)
fails <- function(expr) inherits(try(expr, silent = TRUE), "try-error")
stopifnot(fails(page("")), fails(page(paste(row, row))), fails(page(row, "Other")),
          fails(page(row, stamp = "unknown")),
          fails(page(sub("<td>OK</td>", "", row))), fails(page(sub("OK", "", row))))
cat("CRAN comparison and malformed-page checks passed.\n")
