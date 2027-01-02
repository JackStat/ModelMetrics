# Run the same calls in a 1.x build and in the candidate, and explain each difference.
# Usage: Rscript tools/mm-28/compare.R OLD_LIB CANDIDATE_LIB OUT_DIR NAME
# Each new result has to match a reference written here in base R. Each change has to
# have a reason that applies to that call. Anything else stops the script.
arg <- commandArgs(TRUE)
dir.create(arg[3L], showWarnings = FALSE, recursive = TRUE)
source("tools/mm-28/models.R")
source("tools/mm-28/calls.R")
file <- tempfile(fileext = ".rds")
saveRDS(calls, file)
run <- function(lib) {
  out <- tempfile(fileext = ".rds")
  status <- system2("Rscript", c("--vanilla", "tools/mm-28/run.R", shQuote(normalizePath(lib), if (.Platform$OS.type == "windows") "cmd" else "sh"), file, out))
  if (status != 0L) stop("A call stopped R in ", lib)
  readRDS(out)
}
old <- run(arg[1L])
again <- run(arg[1L])  # issue 29 reported an AUC that changed between calls
new <- run(arg[2L])

# Why a result can change. The names are used in the code below.
reasons <- c(
  cutoff = "A score equal to the cutoff predicts the non-event in every metric. 1.x counted it as the event in specificity, tnr, mcc and kappa only.",
  undefined = "A metric without a denominator, or without one of the classes, is NA with a warning. 1.x returned 0, NaN or an infinite value, or left the class out.",
  counts = "F scores come from the counts, so false alarms without an event give 0. 1.x divided zero by zero.",
  labels = "Classes are matched by name. 1.x used the position of a factor level as its value, so that no row had the value 0.",
  codes = "Numbers other than 0 and 1 need the event argument. 1.x treated them as non-events.",
  ties = "An event and a non-event with the same score count half. 1.x used the order of the rows.",
  missing = "A missing value is an error, or is left out with na_rm = TRUE. 1.x returned NA or scored the other rows.",
  domain = "Values outside the domain of the metric are an error.",
  clipping = "Poisson means are used as given. 1.x limited them to just below 1.",
  columns = "Class columns are matched by name, and unnamed columns need the classes argument. 1.x used their position.",
  rows = "Class probabilities have to sum to 1 in each row.",
  options = "Weights, direction and na_rm are used, and an unknown argument is an error. 1.x ignored them.",
  fitted = "Fitted models are scored on event probabilities or predicted values for the same rows, and ce() applies a cutoff of 0.5. Models without a yes or no outcome are an error.",
  names = "use_names labels the matrix. CRAN 1.2.2.2 doesn’t have the argument.",
  matrix = "A matrix with several columns counts column by column. 1.x returned a wrong AUC.",
  stored = "Dates, times and integer64 are an error. 1.x used the number that R stores for them.",
  unstable = "1.x gave a different AUC in each call. The ranks are now calculated on one thread.")

divide <- function(x, y) if (y == 0) NA_real_ else x / y
rate <- function(fn, y, p, cut, beta = 1) {
  count <- function(x) as.numeric(sum(x))  # products of counts overflow as integers
  tp <- count(y == 1 & p > cut); fp <- count(y == 0 & p > cut)
  fn_ <- count(y == 1 & p <= cut); tn <- count(y == 0 & p <= cut); n <- length(y)
  f <- function(b) divide((1 + b^2) * tp, (1 + b^2) * tp + b^2 * fn_ + fp)
  switch(fn, confusionMatrix = c(tn, fp, fn_, tp), ppv = , precision = divide(tp, tp + fp), npv = divide(tn, tn + fn_),
         recall = , sensitivity = , tpr = divide(tp, tp + fn_), tnr = , specificity = divide(tn, tn + fp), f1Score = f(1), fScore = f(beta),
         mcc = divide(tp * tn - fp * fn_, sqrt(tp + fp) * sqrt(tp + fn_) * sqrt(tn + fp) * sqrt(tn + fn_)),
         kappa = { e <- (tp + fp) * (tp + fn_) + (tn + fn_) * (tn + fp); divide((tp + tn) * n - e, n^2 - e) })
}
area <- function(y, p) { # the share of pairs in the right order, from midranks
  m <- as.numeric(sum(y == 1))
  divide(sum(rank(p)[y == 1]) - m * (m + 1) / 2, m * sum(y == 0))
}
average <- function(x) if (length(x)) mean(x) else NA_real_
loss <- function(fn, y, p) {
  q <- pmin(pmax(p, 1e-15), 1 - 1e-15)
  switch(fn, brier = average((y - p)^2), logLoss = average(-ifelse(y == 1, log(q), log1p(-q))), mae = average(abs(y - p)), mse = average((y - p)^2),
         rmse = sqrt(average((y - p)^2)), msle = average((log1p(y) - log1p(p))^2), rmsle = sqrt(average((log1p(y) - log1p(p))^2)))
}
failure <- "error"
# The right answer for a call, and the reasons for which 1.x may have another.
expected <- function(s) {
  fn <- s$fn
  x <- s$args
  if (!is.null(s$model)) return(expected_model(fn, models[[s$model]], s$model))
  if (inherits(x[[2L]], c("Date", "difftime", "integer64"))) return(list(failure, "stored"))
  several <- is.matrix(x[[1L]]) && nrow(x[[1L]]) > 1L && ncol(x[[1L]]) > 1L || (is.matrix(x[[2L]]) && !fn %in% multi && ncol(x[[2L]]) > 1L)
  flat <- function(z) if (is.factor(z) || is.data.frame(z) || (is.matrix(z) && fn %in% multi)) z else as.vector(unclass(z))
  y <- flat(x[[1L]])
  p <- flat(x[[2L]])
  extra <- setdiff(names(x), c("", "cutoff", "beta", "use_names"))
  if ("wieghts" %in% extra) return(list(failure, "options"))
  if (fn %in% multi) return(expected_classes(fn, y, p))
  if (fn %in% errors) {
    if (anyNA(y) || anyNA(p)) {
      if (!"na_rm" %in% extra) return(list(failure, "missing"))
      keep <- !is.na(y) & !is.na(p)
      return(list(loss(fn, y[keep], p[keep]), "options"))
    }
    if (fn %in% c("msle", "rmsle") && any(y < 0 | p < 0)) return(list(failure, "domain"))
    return(list(loss(fn, y, p), character()))
  }
  if (fn == "ce") {
    if (anyNA(y) || anyNA(p)) return(list(failure, "missing"))
    if (is.factor(y) != is.factor(p)) return(list(failure, "labels"))
    return(list(average(as.character(if (is.factor(y)) y else as.numeric(y)) != as.character(p)), if (is.factor(y)) "labels"))
  }
  if (length(x) > 2L && identical(x[[3L]], "poisson")) return(list(average(-dpois(y, p, log = TRUE)), if (any(p > 1 - 1e-15 | p < 1e-15)) "clipping"))
  if (fn == "gini" && length(unique(y)) > 2L) return(list(failure, "domain"))
  if (length(unique(y[!is.na(y)])) > 2L) return(list(failure, character()))  # 1.x agrees
  why <- character()
  if (is.factor(y) || is.character(y)) {
    y <- as.integer(factor(y)) - 1
    why <- "labels"
  }
  y <- as.numeric(y)
  if (any(!y %in% c(0, 1, NA))) return(list(failure, "codes"))
  if (anyNA(y) || anyNA(p)) return(list(failure, "missing"))
  if (fn %in% losses && any(p < 0 | p > 1)) return(list(failure, "domain"))
  if (identical(x$beta, 0)) return(list(failure, "domain"))
  if ("direction" %in% extra) { p <- -p; why <- c(why, "options") }
  if ("weights" %in% extra) { rows <- rep(seq_along(y), x$weights); y <- y[rows]; p <- p[rows]; why <- c(why, "options") }
  if (fn %in% ranks) {
    value <- if (fn == "auc") area(y, p) else 2 * area(y, p) - 1
    if (fn == "gini" && any(p[y == 1] %in% p[y == 0])) why <- c(why, "ties")
    if (several) why <- c(why, "matrix")
  } else if (fn %in% losses) value <- loss(fn, y, p) else {
    value <- rate(fn, y, p, x$cutoff %||% .5, x$beta %||% 1)
    if (fn %in% c("tnr", "specificity", "mcc", "kappa") && any(p == x$cutoff)) why <- c(why, "cutoff")
    if (fn %in% c("f1Score", "fScore") && !any(y == 1)) why <- c(why, "counts")
    if ("use_names" %in% names(x)) why <- c(why, "names")
  }
  list(value, c(why, if (anyNA(value)) "undefined"))
}
expected_classes <- function(fn, y, q) {
  q <- as.matrix(q)
  lab <- if (is.factor(y)) levels(y) else sort(unique(y))
  if (is.null(colnames(q))) return(list(failure, "columns"))
  why <- if (!identical(colnames(q), lab)) "columns"
  q <- q[, lab, drop = FALSE]
  if (fn == "mlogLoss") {
    if (any(abs(rowSums(q) - 1) > 1e-6)) return(list(failure, "rows"))
    return(list(average(-log(pmin(pmax(q[cbind(seq_along(y), match(as.character(y), lab))], 1e-15), 1 - 1e-15))), why))
  }
  each <- vapply(lab, function(l) area(as.numeric(as.character(y) == l), q[, l]), 0)
  list(unname(c(mean(each), each)), c(why, if (anyNA(each)) "undefined"))
}
expected_model <- function(fn, m, name) {
  ok <- c("mae", "msle", "rmsle")
  if (startsWith(name, "glm,") || name == "lm") ok <- c(ok, "mse", "rmse")
  if (name == "lm") ok <- setdiff(ok, "mae")
  if (m$task == "count") ok <- c(ok, "logLoss")
  if (m$task == "binary") ok <- c(ok, "auc", "gini", "brier", "logLoss", "ce")
  if (!fn %in% ok) return(list(failure, "fitted"))
  value <- if (fn == "ce") mean(m$y != (m$p > .5)) else if (fn == "auc") area(m$y, m$p) else if (fn == "gini") 2 * area(m$y, m$p) - 1 else
    if (fn == "logLoss" && m$task == "count") mean(-dpois(m$y, m$p, log = TRUE)) else loss(fn, m$y, m$p)
  list(value, c("fitted", if (fn == "gini") "ties", if (fn == "logLoss" && m$task == "count") "clipping"))
}

plain <- function(r) if (inherits(r$value, "failed")) failure else as.numeric(unlist(unclass(r$value), use.names = FALSE))
agree <- function(x, y) {
  if (is.character(x) || is.character(y)) return(identical(x, y))
  length(x) == length(y) && identical(is.na(x), is.na(y)) &&
    all(x == y | abs(x - y) <= 1e-12 * pmax(1, abs(y)), na.rm = TRUE)
}
brief <- function(x) if (is.character(x)) x else paste(format(x[seq_len(min(3L, length(x)))], digits = 7, trim = TRUE), collapse = " ")
table <- do.call(rbind, lapply(seq_along(calls), function(i) {
  s <- calls[[i]]
  x <- plain(old[[i]])
  y <- plain(new[[i]])
  want <- expected(s)
  steady <- identical(x, plain(again[[i]]))
  why <- c(want[[2L]], if (!steady) "unstable")
  same <- steady && agree(x, y)
  warned <- length(new[[i]]$warnings)
  data.frame(kind = s$kind, fn = s$fn, old = brief(x), new = brief(y), expected = brief(want[[1L]]),
             status = if (!agree(y, want[[1L]])) "WRONG" else if (identical(x, y) && steady) "identical" else if (same) "equal" else if (length(why)) "changed" else "UNEXPLAINED",
             reason = if (same) "" else paste(why, collapse = ", "), quiet = warned == (!is.character(y) && anyNA(y)))
}))
write.table(table, file.path(arg[3L], paste0(arg[4L], "-calls.tsv")), sep = "\t", quote = FALSE, row.names = FALSE)
bad <- table[table$status %in% c("WRONG", "UNEXPLAINED") | !table$quiet, ]
if (nrow(bad)) print(utils::head(bad, 40L), row.names = FALSE, right = FALSE)
cat(arg[4L], ": ", nrow(table), " calls, ", sum(table$status == "identical"), " identical, ", sum(table$status == "equal"), " equal to 12 digits, ",
    sum(table$status == "changed"), " changed for a known reason, ", nrow(bad), " to look at\n", sep = "")
changed <- table[table$status == "changed", ]
# One line for each reason: the first one that applies to a call.
first <- sub(",.*", "", changed$reason)
summary <- do.call(rbind, lapply(names(reasons), function(r) {
  rows <- changed[first == r, ]
  data.frame(reason = r, calls = nrow(rows), functions = paste(sort(unique(rows$fn)), collapse = " "),
             example = if (nrow(rows)) paste0(rows$kind[1L], ", ", rows$fn[1L], ": ", rows$old[1L], " -> ", rows$new[1L]) else "", why = reasons[[r]])
}))
write.table(summary, file.path(arg[3L], paste0(arg[4L], "-reasons.tsv")), sep = "\t", quote = FALSE, row.names = FALSE)
print(summary[c("reason", "calls", "example")], row.names = FALSE, right = FALSE)
if (nrow(bad)) quit(status = 1L)
