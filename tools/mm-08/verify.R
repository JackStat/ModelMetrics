# Compare the installed package to named_classes and direct pair counting.
lib <- normalizePath("artifacts/library", mustWork = TRUE)
library(ModelMetrics, lib.loc = lib, warn.conflicts = FALSE)
stopifnot(normalizePath(find.package("ModelMetrics")) == file.path(lib, "ModelMetrics"))
same <- function(value, expected) {
  stopifnot(isTRUE(all.equal(value, expected, tolerance = 1e-12)))
}

cases <- jsonlite::read_json("tools/mm-02/fixtures.json")
fixture <- cases[[which(vapply(cases, function(x) x$id == "named_classes", logical(1)))]]
y <- unlist(fixture$input$y)
p <- do.call(rbind, lapply(fixture$input$x, unlist))
colnames(p) <- unlist(fixture$input$classes)
same(fixture$expected$mlogLoss, -log(.8 * .7 * .7) / 3)
same(fixture$expected$mauc, 1)
for (i in 1:3) {
  rest <- setdiff(1:3, i)
  for (perm in list(c(i, rest), c(i, rev(rest)))) {
    x <- p[, perm]
    for (input in list(x, as.data.frame(x))) {
      same(mauc(y, input), list(mauc = fixture$expected$mauc, auc = c(a = 1, b = 1, c = 1)))
      same(mlogLoss(y, input), fixture$expected$mlogLoss)
    }
  }
}
cat("named_classes passed all 6 permutations in both input formats\n")

# Work in the original class coordinates. The package sees shuffled
# predictions and labels with a separate declared order.
set.seed(803)
missing_class <- 0L
for (trial in seq_len(120)) {
  k <- sample(3:7, 1)
  n <- sample(15:45, 1)
  present <- k - as.integer(trial %% 3 == 0)
  truth <- c(seq_len(present), sample.int(present, n - present, replace = TRUE))
  raw <- matrix(sample(0:4, n * k, replace = TRUE), n)
  raw[rowSums(raw) == 0, 1] <- 1
  p <- raw / rowSums(raw)
  labels <- sample(seq(-50, 50, by = 5), k)
  colnames(p) <- as.character(labels)
  order <- sample.int(k)
  physical <- sample.int(k)
  y <- labels[truth]
  x <- p[, physical]
  if (trial %% 2 == 0) {
    x <- as.data.frame(x)
    y <- factor(y, levels = labels[order])
    classes <- NULL
  } else {
    classes <- labels[order]
  }

  ref <- vapply(order, function(j) {
    if (!any(truth == j)) return(NA_real_)
    diff <- outer(p[truth == j, j], p[truth != j, j], "-")
    mean((diff > 0) + (diff == 0) / 2)
  }, numeric(1))
  # Select with a small indicator matrix independent of the package map.
  observed <- rowSums(p * outer(truth, seq_len(k), "=="))
  loss <- -mean(log(pmax(1e-15, pmin(1 - 1e-15, observed))))
  warnings <- character()
  result <- withCallingHandlers(mauc(y, x, classes = classes), warning = function(w) {
    warnings <<- c(warnings, conditionMessage(w))
    invokeRestart("muffleWarning")
  })
  if (present < k) {
    stopifnot(length(warnings) == 1L, grepl("one_class", warnings))
    missing_class <- missing_class + 1L
  } else stopifnot(!length(warnings))
  names(ref) <- as.character(labels[order])
  same(result, list(mauc = mean(ref), auc = ref))
  same(mlogLoss(y, x, classes = classes), loss)
}
cat("120 shuffled samples matched pair counts and observed probabilities, including",
    missing_class, "with an absent class\n")
