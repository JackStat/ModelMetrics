# Run against the installed archive from tools/ci/build.R.
lib <- normalizePath("artifacts/library", mustWork = TRUE)
library(ModelMetrics, lib.loc = lib, warn.conflicts = FALSE)
stopifnot(normalizePath(find.package("ModelMetrics")) == file.path(lib, "ModelMetrics"))

same <- function(value, expected) {
  stopifnot(length(value) == 1L, length(expected) == 1L)
  if (expected == 0 || is.infinite(expected)) {
    stopifnot(identical(value, expected))
  } else if (!is.finite(value) || abs(value / expected - 1) > 1e-12) {
    stop("Observed ", value, " instead of ", expected)
  }
}

cases <- jsonlite::read_json("tools/mm-02/fixtures.json")
names(cases) <- vapply(cases, function(z) z$id, character(1))
for (name in c("count5", "count0", "impossible_count")) {
  z <- cases[[name]]
  value <- logLoss(unlist(z$input$y), unlist(z$input$x), z$input$family)
  same(value, as.numeric(z$expected$poissonLogLoss))
  cat(name, sprintf("%.17g", value), "passed\n")
}

rates <- c(0, .1, 1, 5, 1000)
counts <- c(0, 1, 2, 5, 200, 1000, 1000000)
for (mu in rates) for (y in counts) {
  got <- logLoss(y, mu, "poisson")
  same(got, -dpois(y, mu, log = TRUE))
  # Algebraic check independent of the R math library's Poisson routine.
  if (mu > 0 && y <= 200) same(got, mu - y * log(mu) + sum(log(seq_len(y))))
}
cat(length(counts) * length(rates), "Poisson cases matched dpois across all five rates\n")

eps <- 1e-15
probs <- c(0, 1e-300, eps / 2, eps, 2 * eps, 1e-12, .1, .5, .9,
           1 - 1e-12, 1 - 2 * eps, 1 - eps, 1 - .Machine$double.eps, 1)
for (p in probs) for (y in 0:1) {
  clipped <- max(eps, min(p, 1 - eps))
  same(logLoss(y, p), -dbinom(y, 1, clipped, log = TRUE))
}
cat(2 * length(probs), "binomial cases matched dbinom after clipping\n")

set.seed(707)
for (trial in seq_len(100)) {
  n <- sample(10:100, 1)
  w <- sample(c(0, .25, 1, 3, NA), n, TRUE)
  w[1L] <- 1
  for (family in c("binomial", "poisson")) {
    binary <- family == "binomial"
    y <- sample(c(if (binary) 0:1 else counts, NA), n, TRUE)
    x <- sample(c(if (binary) probs else rates, NaN), n, TRUE)
    y[1L] <- 1
    x[1L] <- .1
    use <- complete.cases(y, x, w) & w > 0
    actual <- y[use]
    predicted <- x[use]
    loss <- if (binary) {
      -dbinom(actual, 1, pmin(1 - eps, pmax(eps, predicted)), log = TRUE)
    } else {
      -dpois(actual, predicted, log = TRUE)
    }
    same(logLoss(y, x, family, weights = w, na_rm = TRUE), weighted.mean(loss, w[use]))
  }
}
cat("200 weighted samples matched independently filtered references\n")

# Model checks stay outside R CMD check. Use conditional predictions as
# the reference, independently of the slots consumed by the adapter.
group <- factor(rep(1:8, each = 8))
data <- data.frame(group, count = rep(c(1, 2, 3, 5, 7, 9, 12, 15), each = 8) + rep(0:1, 32),
                   event = as.integer(rep(1:8, 8) <= as.integer(group)))
for (family in c("poisson", "binomial")) {
  data$y <- if (family == "poisson") data$count else data$event
  fit <- lme4::glmer(y ~ 1 + (1 | group), data = data, family = family)
  mu <- predict(fit, type = "response", re.form = NULL)
  ref <- if (family == "poisson") dpois(data$y, mu, log = TRUE) else
    dbinom(data$y, 1, mu, log = TRUE)
  same(logLoss(fit), -mean(ref))
  cat("Conditional", family, "mixed model matched response-scale reference\n")
}
