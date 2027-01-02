# Class a wins three of four pairs. Classes b and c win every pair.
labels <- c("a", "a", "b", "c")
probs <- cbind(a = c(.7, .3, .2, .4), b = c(.2, .5, .6, .2), c = c(.1, .2, .2, .4))

test_that("class columns return both metrics and the class table in one report", {
  z <- modelMetrics(labels, probs, c("mlogLoss", "mauc"), type = "probability", details = "by_class")
  expect_named(z, c("summary", "details", "diagnostics"))
  expect_equal(z$summary, data.frame(n_input = 4L, n_retained = 4L, weight_sum = 4,
                                     mlogLoss = -log(.7 * .3 * .6 * .4) / 4, mauc = 11/12))
  expect_equal(z$details, list(by_class = data.frame(
    class = c("a", "b", "c"), n_retained = c(2L, 1L, 1L), weight_sum = c(2, 1, 1),
    auc = c(3/4, 1, 1), stringsAsFactors = FALSE)))
  expect_equal(z$diagnostics$rows, data.frame(n_input = 4L, n_retained = 4L,
                                              n_dropped = 0L, weight_sum = 4))
  expect_identical(nrow(z$diagnostics$undefined), 0L)
  expect_identical(modelMetrics(labels, probs, "mauc", average = "prevalence")$summary$mauc, 3.5/4)
  # With weights 1, 3, 2, 2 the lighter member of a beats mass 4 and the
  # heavier one beats only the mass of 2 in b, so a wins 10 of 16 units.
  z <- modelMetrics(labels, probs, "mauc", weights = c(1, 3, 2, 2), average = "prevalence",
                    details = "by_class")
  expect_equal(z$details$by_class[-1], data.frame(n_retained = c(2L, 1L, 1L), weight_sum = c(4, 2, 2),
                                                  auc = c(10/16, 1, 1)))
  expect_equal(z$summary$mauc, (4 * 10/16 + 2 + 2) / 8)
  # Tables need no scalar, and an unrequested table stays out.
  z <- modelMetrics(labels, probs, details = "by_class")
  expect_named(z$summary, c("n_input", "n_retained", "weight_sum"))
  expect_equal(z$details$by_class$auc, c(3/4, 1, 1))
  expect_identical(modelMetrics(labels, probs, "mauc")$details,
                   modelMetrics(0:1, 0:1, "auc")$details)
})

test_that("multiclass reports equal separate calls under every row and column layout", {
  set.seed(2021)
  for (trial in 1:40) {
    k <- 2L + trial %% 4L
    n <- sample(10:50, 1)
    vocabulary <- sample(c("b", "01", "1", "z z", "a"))[seq_len(k)]
    y <- factor(sample(c(vocabulary, NA), n, TRUE, c(rep(4, k), 1)), levels = vocabulary)
    raw <- matrix(sample(1:6, n * k, TRUE), n, dimnames = list(NULL, sample(vocabulary)))
    p <- raw / rowSums(raw)
    p[sample(length(p), 2)] <- NA
    if (trial %% 2) p <- as.data.frame(p, check.names = FALSE)
    w <- if (trial %% 3) sample(c(0, .25, 1, 3, NA), n, TRUE)
    avg <- c("macro", "prevalence")[1 + trial %% 2]
    before <- serialize(list(y, p, w), NULL)
    expect_silent(z <- modelMetrics(y, p, c("mauc", "mlogLoss"), type = "probability", weights = w,
                                    na_rm = TRUE, average = avg, details = "by_class"))
    expect_identical(serialize(list(y, p, w), NULL), before)
    alone <- suppressWarnings(mauc(y, p, weights = w, na_rm = TRUE, average = avg))
    expect_identical(z$summary$mauc, alone$mauc)
    expect_identical(z$details$by_class$auc, unname(alone$auc))
    expect_identical(z$details$by_class$class, vocabulary)
    expect_identical(z$summary$mlogLoss, suppressWarnings(mlogLoss(y, p, weights = w, na_rm = TRUE)))
    keep <- !is.na(y) & !rowSums(is.na(p)) & !(if (is.null(w)) FALSE else is.na(w))
    mass <- if (is.null(w)) rep(1, n) else w
    expect_identical(z$details$by_class$n_retained, as.vector(table(y[keep])))
    expect_equal(z$details$by_class$weight_sum,
                 vapply(vocabulary, function(name) sum(mass[keep & y %in% name]), 0, USE.NAMES = FALSE))
    expect_equal(sum(z$details$by_class$weight_sum), z$summary$weight_sum)
    # Scores skip the simplex check but rank the same way.
    expect_identical(modelMetrics(y, p, "mauc", weights = w, na_rm = TRUE, average = avg)$summary$mauc,
                     alone$mauc)
    named <- as.matrix(p)[, vocabulary]
    expect_identical(modelMetrics(y, unname(named), c("mauc", "mlogLoss"), classes = vocabulary,
                                  type = "probability", weights = w, na_rm = TRUE, average = avg)$summary,
                     z$summary)
  }
})

test_that("one scan serves the multiclass request and each class is ranked once", {
  ns <- asNamespace("ModelMetrics")
  calls <- c(input_rows_ = 0, observed_probabilities_ = 0, auc_ = 0, weighted_auc_ = 0, log_loss_ = 0)
  watch <- function(name) {
    force(name)
    real <- get(name, ns)
    function(...) {
      calls[[name]] <<- calls[[name]] + 1
      real(...)
    }
  }
  local_mocked_bindings(
    input_rows_ = watch("input_rows_"), observed_probabilities_ = watch("observed_probabilities_"),
    auc_ = watch("auc_"), weighted_auc_ = watch("weighted_auc_"), log_loss_ = watch("log_loss_"),
    .package = "ModelMetrics")
  count <- function(...) {
    calls[] <<- 0
    modelMetrics(labels, probs, ...)
    unname(calls)
  }
  both <- c("mauc", "mlogLoss")
  expect_identical(count(both, type = "probability", details = "by_class"), c(1, 1, 3, 0, 1))
  expect_identical(count(both, type = "probability", weights = 1:4, details = "by_class"), c(1, 1, 0, 3, 1))
  expect_identical(count("mlogLoss", type = "probability"), c(1, 1, 0, 0, 1))
  expect_identical(count("mauc"), c(1, 0, 3, 0, 0))
})

test_that("undefined class areas carry reasons and keep the loss", {
  ask <- function(y, p = probs, ...) modelMetrics(y, p, c("mauc", "mlogLoss"), type = "probability",
                                                  details = "by_class", ...)
  # Without c, class b wins two pairs, ties one and loses one.
  y <- factor(c("a", "a", "b", "b"), levels = c("a", "b", "c"))
  expect_silent(z <- ask(y))
  expect_identical(z$summary$mauc, NA_real_)
  expect_equal(z$summary$mlogLoss, -log(.7 * .3 * .6 * .2) / 4)
  expect_equal(z$details$by_class$auc, c(3/4, 5/8, NA))
  expect_identical(z$diagnostics$undefined,
                   data.frame(table = c("summary", "by_class"), row = c(1L, 3L),
                              metric = c("mauc", "auc"), reason = "one_class", stringsAsFactors = FALSE))
  # Zero weight removes c from every comparison, but its row is retained.
  expect_silent(z <- ask(labels, weights = c(1, 1, 1, 0)))
  expect_identical(z$details$by_class$n_retained, c(2L, 1L, 1L))
  expect_identical(z$details$by_class$weight_sum, c(2, 1, 0))
  expect_identical(z$diagnostics$undefined$row, c(1L, 3L))
  expect_silent(z <- ask(rep("a", 4), classes = c("a", "b", "c")))
  expect_identical(z$diagnostics$undefined$row, c(1L, 1:3))
  expect_identical(unique(z$diagnostics$undefined$reason), "one_class")
  expect_silent(z <- ask(labels, weights = rep(0, 4)))
  expect_identical(z$diagnostics$undefined$metric, c("mauc", "mlogLoss", "auc", "auc", "auc"))
  expect_identical(unique(z$diagnostics$undefined$reason), "zero_weight")
  expect_silent(z <- ask(factor(rep(NA, 4), levels = c("a", "b", "c")), na_rm = TRUE))
  expect_identical(unique(z$diagnostics$undefined$reason), "empty")
  expect_identical(z$diagnostics$rows, data.frame(n_input = 4L, n_retained = 0L,
                                                  n_dropped = 4L, weight_sum = 0))
  expect_identical(z$details$by_class$n_retained, c(0L, 0L, 0L))
  expect_silent(z <- ask(character(), probs[0, ], classes = c("a", "b", "c")))
  expect_identical(z$summary$n_input, 0L)
})

test_that("multiclass requests are explicit and validated before scoring", {
  ask <- function(..., y = labels, p = probs) modelMetrics(y, p, ...)
  expect_error(ask(), "at least one.*mauc, mlogLoss.*by_class")
  expect_error(ask("auc"), "Unknown metrics for class columns: auc.*mauc, mlogLoss")
  expect_error(ask("mauc", details = "confusion"), "Unknown details for class columns: confusion.*by_class")
  expect_error(ask(c("mauc", "mauc")), "distinct")
  expect_error(ask("mlogLoss"), 'type = "probability"')
  expect_error(ask("mauc", type = "labels"), "type must be")
  expect_error(ask("mauc", average = "micro"), "macro.*prevalence")
  expect_error(ask("mlogLoss", type = "probability", average = "macro"), "average does not apply")
  for (option in list(list(cutoff = .5), list(thresholds = .5), list(event = "a"), list(beta = 2),
                      list(inclusive = TRUE), list(direction = "lower"), list(fpr_range = c(0, .5))))
    expect_error(do.call(ask, c("mauc", option)), paste(names(option), "does not apply to class columns"))
  expect_error(ask("mauc", group_by = labels), "unused")
  # Scores need not be probabilities. Declared probabilities must be.
  expect_equal(ask("mauc", p = probs * 10 - 3)$summary$mauc, 11/12)
  expect_error(ask("mauc", p = probs * 2, type = "probability"), "\\[0,1\\]")
  expect_error(ask("mauc", p = probs / 2, type = "probability"), "sum to one")
  expect_error(ask("mauc", p = unname(probs)), "class")
  expect_error(ask("mauc", y = c("a", "a", "b", "d")), "vocabulary")
  expect_error(ask("mauc", y = c(NA, "a", "b", "c")), "Missing actual")
  expect_error(ask("mauc", p = replace(probs, 1, Inf)), "finite")
  expect_error(ask("mauc", y = labels[1:3]), "one row per outcome")
  expect_error(ask("mauc", p = cbind(a = letters[1:4], b = "x")), "numeric")
})
