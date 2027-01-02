# Save the inputs and the expected answers once, so that every session reads
# the same values. Usage: Rscript tools/mm-25/inputs.R DIR [SIZES]
a <- commandArgs(TRUE)
source("tools/mm-25/cases.R")
dir.create(a[1], recursive = TRUE, showWarnings = FALSE)
sizes <- if (is.na(a[2])) headline else as.numeric(strsplit(a[2], ",")[[1]])
for (n in sizes) {
  e <- make_inputs(n)
  mine <- Filter(function(x) n %in% x$sizes, cases)
  e$want <- lapply(mine, function(x) as.numeric(eval(x$want, e)))
  saveRDS(as.list(e), file.path(a[1], paste0(format(n, scientific = FALSE), ".rds")), compress = FALSE)
  cat(format(n, scientific = FALSE), "rows,", length(mine), "cases\n")
}
