# Run from the root after building and installing the source archive.
lib <- normalizePath("artifacts/library", mustWork = TRUE)
library(ModelMetrics, lib.loc = lib, warn.conflicts = FALSE)
stopifnot(normalizePath(find.package("ModelMetrics")) == file.path(lib, "ModelMetrics"))
same <- function(a, b) stopifnot(isTRUE(all.equal(a, b, tolerance = 1e-12)))

fixtures <- jsonlite::read_json("tools/mm-02/fixtures.json")
f <- fixtures[[which(vapply(fixtures, function(x) x$id == "named_classes", logical(1)))]]
p <- do.call(rbind, lapply(f$input$x, unlist))
colnames(p) <- unlist(f$input$classes)
for (j in 1:3) {
  rest <- setdiff(1:3, j)
  for (order in list(c(j, rest), c(j, rev(rest)))) {
    for (scores in list(p[, order], as.data.frame(p[, order]))) {
      for (avg in c("macro", "prevalence")) {
        z <- mauc(unlist(f$input$y), scores, weights = c(1, 2, 3), average = avg)
        same(z, list(mauc = f$expected$mauc, auc = c(a = 1, b = 1, c = 1)))
      }
    }
  }
}
cat("named_classes passed both averages, six column orders and both input formats\n")

# Work in label coordinates and enumerate every positive-negative pair.
area <- function(member, score, weight) {
  yes <- which(member & weight > 0)
  no <- which(!member & weight > 0)
  if (!length(yes) || !length(no)) return(NA_real_)
  credit <- outer(score[yes], score[no], ">") + outer(score[yes], score[no], "==") / 2
  pairs <- outer(weight[yes], weight[no])
  sum(credit * pairs) / sum(pairs)
}

set.seed(1609)
undefined <- 0L
worst <- 0
for (i in 1:240) {
  k <- sample(2:8, 1)
  n <- sample(10:40, 1)
  labels <- paste0("class-", sample.int(100, k))
  truth <- c(labels, sample(labels, n - k, replace = TRUE))
  scores <- matrix(sample(-2:3, n * k, replace = TRUE), n, dimnames = list(NULL, labels))
  w <- sample(0:5, n, replace = TRUE)
  w[1:k] <- seq_len(k)
  if (i %% 4 == 0) w[truth == labels[k]] <- 0
  order <- sample(labels)
  reference <- vapply(order, function(name) area(truth == name, scores[, name], w), 0)
  mass <- vapply(order, function(name) sum(w[truth == name]), 0)
  if (anyNA(reference)) undefined <- undefined + 1L
  y <- factor(truth, levels = order)
  x <- scores[, sample(labels)]
  if (i %% 2 == 0) x <- as.data.frame(x)
  ix <- sample.int(n)
  freq <- rep(seq_len(n), w)
  for (avg in c("macro", "prevalence")) {
    expected <- if (avg == "macro") mean(reference) else sum(mass * reference) / sum(w)
    warnings <- character()
    z <- withCallingHandlers(mauc(y, x, weights = w, average = avg), warning = function(cnd) {
      warnings <<- c(warnings, conditionMessage(cnd))
      invokeRestart("muffleWarning")
    })
    stopifnot(length(warnings) == as.integer(anyNA(reference)))
    if (length(warnings))
      stopifnot(all(vapply(names(reference)[is.na(reference)], function(name)
        grepl(name, warnings, fixed = TRUE), logical(1))))
    same(z, list(mauc = expected, auc = reference))
    if (avg == "macro") same(z$mauc, mean(z$auc))
    worst <- max(worst, abs(reference - z$auc), abs(expected - z$mauc), na.rm = TRUE)
    same(suppressWarnings(mauc(y[ix], x[ix, ], weights = w[ix] * .37, average = avg)), z)
    same(suppressWarnings(mauc(y[freq], x[freq, ], average = avg)), z)
  }
}
cat("240 weighted samples matched pair credit, row permutations, rescaling and replication\n")
cat(undefined, "samples had undefined classes. Maximum absolute error", worst, "\n")
