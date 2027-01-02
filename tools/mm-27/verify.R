# Run from the root after building and installing the source archive. Needs Node.
lib <- normalizePath("artifacts/library", mustWork = TRUE)
library(ModelMetrics, lib.loc = lib, warn.conflicts = FALSE)
stopifnot(normalizePath(find.package("ModelMetrics")) == file.path(lib, "ModelMetrics"))
.libPaths(c(lib, .libPaths()))
set.seed(27)
same <- function(a, b) stopifnot(identical(is.na(a), is.na(b)), all(abs(a - b) <= 1e-12 * pmax(1, abs(b)), na.rm = TRUE))

# Each article's code runs in a new R session, with the checks of the numbers in its text.
guides <- c("start", "choosing", "auc-pairs", "calibration", "rare-events")
scripts <- vapply(guides, function(g) {
  script <- tempfile(fileext = ".R")
  knitr::purl(file.path("vignettes/articles", paste0(g, ".Rmd")), script, documentation = 0L, quiet = TRUE)
  script
}, "")
Sys.setenv(R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep))
for (g in guides) {
  out <- suppressWarnings(system2("Rscript", c("--vanilla", shQuote(scripts[[g]])), stdout = TRUE, stderr = TRUE))
  if (!is.null(attr(out, "status"))) stop(g, " failed\n", paste(tail(out, 5L), collapse = "\n"))
}
cat("The code of", length(guides), "articles runs in a new session\n")

# The examples in the text are the fixtures from the contract.
fixtures <- jsonlite::read_json("tools/mm-02/fixtures.json", simplifyVector = TRUE, simplifyDataFrame = FALSE)
names(fixtures) <- vapply(fixtures, `[[`, "", "id")
session <- function(g) {
  space <- new.env(parent = globalenv())
  utils::capture.output(suppressPackageStartupMessages(source(scripts[[g]], local = space)))
  space
}
s <- session("calibration")
for (m in c("a", "b")) {
  f <- fixtures[[paste0("article_", m)]]
  stopifnot(identical(as.numeric(s$y), as.numeric(f$input$y)), identical(s[[m]], f$input$x))
  same(unname(s$evaluate(s[[m]])[c("AUC", "Brier", "Recall")]), c(f$expected$auc, f$expected$brier, f$expected$recall))
}
s <- session("auc-pairs")
f <- fixtures$tie
stopifnot(identical(as.numeric(s$y), as.numeric(f$input$y)), identical(s$score, f$input$x))
same(c(auc(s$y, s$score), gini(s$y, s$score)), c(f$expected$auc, f$expected$gini))
cat("The article_a, article_b and tie fixtures match the articles\n")

# The table of metrics describes each exported function correctly.
table <- new.env(parent = globalenv())
invisible(utils::capture.output(source("tools/site/picker.R", local = table)))
metrics <- table$metrics
listed <- unlist(lapply(metrics, `[[`, "functions"))
stopifnot(!anyDuplicated(listed), setequal(listed, getNamespaceExports("ModelMetrics")))
for (k in c("task", "input", "goal", "cutoff")) {
  allowed <- names(table[[c(task = "tasks", input = "inputs", goal = "goals", cutoff = "cutoffs")[[k]]]])
  stopifnot(setequal(unlist(lapply(metrics, `[[`, k)), allowed))  # each choice finds something
}
y <- rep(0:1, each = 20)
p <- c(stats::runif(20, .02, .7), stats::runif(20, .3, .98))
perfect <- ifelse(y == 1, .9, .1)
classes <- factor(rep(c("a", "b", "c"), length.out = 40))
columns <- outer(as.character(classes), levels(classes), "==") * 1
colnames(columns) <- levels(classes)
reports <- c("modelMetrics", "binaryMetrics")
fails <- function(expr) inherits(try(suppressWarnings(expr), silent = TRUE), "try-error")
number <- function(f, x) if (is.list(x)) x[[c(mauc = "mauc", ranking_curves = "auc", calibration_table = "ece")[[f]]]] else x
best <- 0L
for (m in metrics) for (f in setdiff(m$functions, reports)) {
  fn <- get(f)
  takes <- names(formals(utils::getS3method(f, "default", optional = TRUE) %||% fn))
  # ce() compares labels, and only uses its cutoff with type = "score".
  stopifnot(("cutoff" %in% takes && f != "ce") == (m$cutoff == "yes"))
  at <- function(x, cut = .5) suppressWarnings(if (m$cutoff == "yes") fn(y, x, cutoff = cut) else fn(y, x))
  if ("event" %in% m$task && f != "ce") {
    # Anything that takes scores accepts numbers outside 0 to 1. The others refuse them.
    stopifnot(fails(at(2 * p + 1)) == !"scores" %in% m$input)
    if (m$cutoff == "yes") stopifnot(!identical(at(p, .4), at(p, .6)))
  }
  if (!is.na(m$best)) {
    top <- if ("classes" %in% m$task && f != "ce") fn(classes, columns) else if (f == "calibration_table") fn(y, as.numeric(y)) else
      if (f %in% c("brier", "logLoss", "ce") || "amounts" %in% m$task) fn(y, y) else at(perfect)
    stopifnot(abs(number(f, top) - m$best) < 1e-12)
    best <- best + 1L
  }
}
stopifnot(ce(c("a", "b", "c"), c("a", "b", "c")) == 0, best >= 30L)
# The relations and special cases in its notes.
quiet <- suppressWarnings
all_on <- rep(.9, 40)
all_off <- rep(.1, 40)
same(c(gini(y, p), fnr(y, p), youdenJ(y, p), jaccard(y, p)),
     c(2 * auc(y, p) - 1, 1 - recall(y, p), 2 * balancedAccuracy(y, p) - 1, f1Score(y, p) / (2 - f1Score(y, p))))
same(c(recall(y, all_on), tnr(y, all_off), balancedAccuracy(y, all_on), balancedAccuracy(y, all_off)), c(1, 1, .5, .5))
stopifnot(is.na(quiet(mcc(y, all_on, .5))), is.na(quiet(lrPlus(y, perfect))), is.na(quiet(diagnosticOdds(y, perfect))),
          rmsle(10, 5) > rmsle(10, 15), lrMinus(rep(0:1, each = 2), c(.1, .9, .1, .9)) == 1)
cat("The table of metrics lists", length(listed), "functions in", length(metrics), "rows, and", best, "best values are right\n")

# The demo and the filters give the same answers as R.
one <- function() {
  n <- sample(2:12, 1L)
  repeat if (length(unique(y <- sample(0:1, n, TRUE))) == 2L) break
  p <- sample(if (stats::runif(1) < .5) 0:100 else c(0, 10, 50, 90, 100), n, TRUE)
  list(y = y, p = p, cut = sample(c(0:100, rep(p, 10L)), 1L))  # often equal to a probability
}
cases <- c(list(list(y = c(0, 0, 1, 1), p = c(10, 20, 30, 40), cut = 50), list(y = c(0, 0, 1, 1), p = c(10, 20, 80, 90), cut = 50)),
           replicate(1000L, one(), simplify = FALSE))
rows <- lapply(metrics, function(m) lapply(m[c("task", "input", "goal", "cutoff")], paste, collapse = " "))
choices <- expand.grid(task = c("", names(table$tasks)), input = c("", names(table$inputs)), goal = c("", names(table$goals)),
                       cutoff = c("", names(table$cutoffs)), stringsAsFactors = FALSE)
file <- tempfile()
jsonlite::write_json(list(cases = cases, rows = rows, choices = choices), file, auto_unbox = TRUE, digits = NA)
answer <- jsonlite::fromJSON(system2("node", "tools/mm-27/demo.js", stdin = file, stdout = TRUE))
expected <- t(vapply(cases, function(s) {
  p <- s$p / 100
  cut <- s$cut / 100
  event <- s$p[s$y == 1]
  other <- s$p[s$y == 0]
  quiet(c(auc(s$y, p), brier(s$y, p), logLoss(s$y, p), recall(s$y, p, cut), precision(s$y, p, cut),
          confusionMatrix(s$y, p, cutoff = cut), sum(outer(event, other, ">")), sum(outer(event, other, "==")), length(event) * length(other)))
}, numeric(12)))
same(c(answer$scored), c(expected))
undefined <- sum(is.na(expected[, 5L]))
stopifnot(undefined > 10L, sum(expected[, 11L] > 0) > 100L)
fits <- vapply(metrics, function(m) Reduce(`&`, lapply(names(choices), function(k) choices[[k]] == "" | choices[[k]] %in% m[[k]])), logical(nrow(choices)))
stopifnot(identical(answer$shown, apply(fits * 1, 1L, paste, collapse = "")))
cat("The demo agrees with R on", length(cases), "cases,", undefined, "of them without a precision, and the filters on", nrow(choices), "choices\n")

# The home page table, for readers without JavaScript, is right.
home <- readLines("pkgdown/index.md", encoding = "UTF-8")
space <- new.env()
eval(parse(text = grep("^(y <- |p <- )", home, value = TRUE)), space)
cells <- regmatches(home, gregexpr("(?<=>)[0-9.]+( of [0-9]+)?(?=<)", home, perl = TRUE))
cells <- do.call(rbind, cells[lengths(cells) == 5L])
stopifnot(nrow(cells) == 5L)
for (i in seq_len(nrow(cells))) {
  m <- confusionMatrix(space$y, space$p, cutoff = as.numeric(cells[i, 1L]))
  stopifnot(cells[i, 2L] == paste(m[2, 2], "of", sum(m[, 2])), cells[i, 3L] == paste(m[2, 1], "of", sum(m[, 1])))
  same(as.numeric(cells[i, 4:5]), c(recall(space$y, space$p, as.numeric(cells[i, 1L])), fpr(space$y, space$p, as.numeric(cells[i, 1L]))))
}
cat("The table on the home page matches at", nrow(cells), "cutoffs\n")
