# Small synthetic tables exercise the same parser used for public listings.
directory <- dirname(sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)))
source(file.path(directory, "review.R"))
section <- function(label, fields, rows) {
  paste0("<div><div><button>", label, "</button></div><table><thead><tr><th>",
         paste(fields, collapse = "</th><th>"), "</th></tr></thead><tbody>",
         rows, "</tbody></table></div>")
}
row <- function(...) paste0("<tr><td>", paste(c(...), collapse = "</td><td>"), "</td></tr>")
calendar <- section("OpenVal Release Calendar", c("Release", "Package Request Cutoff", "Release Date"),
                    paste0(row("OpenVal1", "", "1-Jan-25"), row("OpenVal2", "1-Oct-25", "1-Jan-26")))
current <- section("OpenVal1", c("Package Name", "Version"), row("ModelMetricsExtra", "2.0"))
future <- section("Future OpenVal Packages", c("Package Name", "Planned Release"),
                  row("ModelMetrics", "OpenVal2"))
parse <- function(now = current, plan = future, dates = calendar) {
  read_listings(charToRaw(paste0("<html><body>", now, plan, dates, "</body></html>")))
}
x <- parse()
stopifnot(identical(x$edition, c("OpenVal1", "OpenVal2")), all(x$version == ""),
          identical(x$section, c("released", "future")), x$cutoff[2] == "1-Oct-25")
added <- parse(sub("ModelMetricsExtra", "ModelMetrics", current))
stopifnot(identical(added$version, c("2.0", "")))
stopifnot(parse(plan = sub("ModelMetrics", "Another", future))$edition[2] == "absent")
stopifnot(parse(plan = sub("OpenVal2", "TBD", future))$edition[2] == "TBD")
fails <- function(expr) inherits(try(expr, silent = TRUE), "try-error")
stopifnot(fails(parse(now = "")), fails(parse(plan = "")), fails(parse(dates = "")),
          fails(parse(paste0(current, current))), fails(parse(sub("Version", "Date", current))),
          fails(parse(sub("<td>2.0</td>", "", current))),
          fails(parse(plan = sub("OpenVal2", "OpenVal3", future))))
cat("OpenVal listing checks passed.\n")
