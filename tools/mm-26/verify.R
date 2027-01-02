# Run from the root after building and installing the source archive.
lib <- normalizePath("artifacts/library", mustWork = TRUE)
library(ModelMetrics, lib.loc = lib, warn.conflicts = FALSE)
stopifnot(normalizePath(find.package("ModelMetrics")) == file.path(lib, "ModelMetrics"))

# Every topic has its parts, and every exported name leads to one.
files <- list.files("man", "[.]Rd$", full.names = TRUE)
topics <- lapply(files, tools::parse_Rd)
names(topics) <- sub("[.]Rd$", "", basename(files))
parts <- function(rd) {
  tags <- sub("^\\\\", "", vapply(rd, attr, "", "Rd_tag"))
  named <- vapply(rd[tags == "section"], function(s) trimws(paste(unlist(s[[1L]]), collapse = "")), "")
  c(tags[tags != "section"], named)
}
text <- function(rd, tag) trimws(vapply(Filter(function(s) attr(s, "Rd_tag") == paste0("\\", tag), rd),
                                       function(s) paste(unlist(s), collapse = ""), ""))
groups <- jsonlite::read_json("tools/site/sections.json")
datasets <- names(groups[["Example data"]])
tags <- function(x) c(attr(x, "Rd_tag"), if (is.list(x)) unlist(lapply(x, tags)))
missing_parts <- 0L
guides <- c("fitted_metrics", "modelMetrics")  # both link to the metrics they use
for (topic in names(topics)) {
  rd <- topics[[topic]]
  need <- c("title", "description", "examples", "seealso"[!topic %in% datasets],
            if (topic != "fitted_metrics") c("usage", if (topic %in% datasets) c("format", "source") else c("arguments", "value")),
            if (!topic %in% c(datasets, guides)) "references")
  lacks <- setdiff(need, parts(rd))
  if (!topic %in% c(datasets, guides, "confusionMatrix") && !any(c("\\eqn", "\\deqn") %in% tags(rd))) lacks <- c(lacks, "equation")
  if (length(lacks)) cat(topic, ".Rd has no ", paste(lacks, collapse = " or "), "\n", sep = "")
  missing_parts <- missing_parts + length(lacks)
}
stopifnot(missing_parts == 0L)
aliases <- lapply(topics, text, "alias")
exports <- getNamespaceExports("ModelMetrics")
stopifnot(all(exports %in% unlist(aliases)), !anyDuplicated(unlist(aliases)))
indexed <- c(unlist(lapply(groups, names)), "fitted_metrics")  # the model guide has its own section
stopifnot(setequal(indexed, names(topics)))
cat(length(topics), "topics have every part, and", length(exports), "exported names lead to one\n")

# Every example runs, and the numbers in its comments are the results.
numbers <- function(comment) {
  found <- regmatches(comment, gregexpr("(?<![A-Za-z0-9.])[0-9]*[.]?[0-9]+(/[0-9]+)?(?![0-9.]*[A-Za-z(])", comment, perl = TRUE))[[1L]]
  value <- vapply(strsplit(found, "/"), function(x) as.numeric(x[1L]) / if (length(x) > 1L) as.numeric(x[2L]) else 1, 0)
  digits <- ifelse(grepl(".", found, fixed = TRUE), nchar(sub(".*[.]", "", found)), NA)
  data.frame(value, within = ifelse(is.na(digits), 1e-12, .5 * 10^-digits + 1e-12), exact = is.na(digits) & !grepl("/", found))
}
agrees <- function(comment, result) {
  values <- suppressWarnings(as.numeric(unlist(Filter(is.numeric, rapply(list(result), unclass, how = "list")[[1L]] |>
                                                       (\(x) if (is.list(x)) x else list(x))()))))
  if (grepl("^(NA|Inf)\\b", comment)) return(identical(format(values), sub("\\W.*", "", comment)))
  want <- numbers(comment)
  hit <- vapply(seq_len(nrow(want)), function(i) any(abs(values - want$value[i]) <= want$within[i], na.rm = TRUE), NA)
  # One number: the comment has to give it. A table: it has to hold each fraction and decimal.
  if (length(values) == 1L) any(hit) else all(hit[!want$exact])
}
ran <- compared <- wrong <- 0L
for (topic in names(topics)) {
  script <- tempfile(fileext = ".R")
  tools::Rd2ex(topics[[topic]], script)
  code <- parse(script, keep.source = TRUE)
  lines <- readLines(script, encoding = "UTF-8")
  last <- vapply(attr(code, "srcref"), function(r) r[3L], 0L)
  end <- vapply(attr(code, "srcref"), function(r) r[6L], 0L)
  space <- new.env(parent = globalenv())
  for (i in seq_along(code)) {
    comment <- trimws(substring(lines[last[i]], end[i] + 1L))
    warned <- NULL
    result <- withVisible(withCallingHandlers(eval(code[[i]], space), warning = function(w) {
      warned <<- conditionMessage(w)
      invokeRestart("muffleWarning")
    }))
    ran <- ran + 1L
    if (!is.null(warned) && !grepl("with a warning", comment)) stop(topic, ": unexpected warning, ", warned, call. = FALSE)
    if (!result$visible || !grepl("^#", comment)) next
    comment <- trimws(sub("^#+", "", comment))
    if (!grepl("[0-9]|^NA|^Inf", comment)) next
    if (!agrees(comment, result$value)) {
      cat(topic, ".Rd says \"", comment, "\" about\n", sep = "")
      print(result$value)
      wrong <- wrong + 1L
    }
    compared <- compared + 1L
  }
}
cat(ran, "example calls ran, and", compared, "results match their comment\n")
stopifnot(wrong == 0L, compared >= 50L)

# The ticket's fixtures, as they appear in the help.
fixtures <- jsonlite::read_json("tools/mm-02/fixtures.json")
names(fixtures) <- vapply(fixtures, function(f) f$id, "")
same <- function(a, b) stopifnot(abs(a - b) <= 1e-12)
f <- fixtures$all_tied
y <- unlist(f$input$y)
x <- unlist(f$input$x)
z <- ranking_curves(y, x)
same(c(auc(y, x), gini(y, x), z$ks, z$average_precision), c(.5, 0, 0, .5))
same(c(auc(y, x), gini(y, x)), c(f$expected$auc, f$expected$gini))
b <- fixtures$bins
z <- calibration_table(unlist(b$input$y), unlist(b$input$x), bins = unlist(b$input$bins))
same(c(z$ece, z$oe), c(b$expected$ece, b$expected$oe))
n <- fixtures$named_classes
y <- unlist(n$input$y)
x <- do.call(rbind, lapply(n$input$x, unlist))
colnames(x) <- unlist(n$input$classes)
stopifnot(!identical(colnames(x), sort(unique(y))))  # the columns are in another order
same(c(mauc(y, x)$mauc, mlogLoss(y, x)), c(n$expected$mauc, n$expected$mlogLoss))
cat("The all_tied, named_classes and bins fixtures match\n")

# Each changed default still has a different result in 1.2.2.2.
source("tools/mm-26/changes.R")
old <- read.delim("tools/mm-26/evidence/old.tsv", quote = "", na.strings = character(), colClasses = "character")
calls <- unlist(lapply(changes, function(s) vapply(s, `[[`, "", 1L)), use.names = FALSE)
stopifnot(setequal(calls, old$call), !anyDuplicated(calls))
now <- vapply(calls, result, "")
stopifnot(now != old$result[match(calls, old$call)])
cat(length(calls), "calls in the migration article differ between 1.2.2.2 and 2.0\n")
