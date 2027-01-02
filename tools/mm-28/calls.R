# The calls that are made in each build. Every entry has a function, its arguments
# and the kind of input. 1.x doesn't check lengths or class indices, and reads outside
# the data if they are wrong, so those calls are left out.
set.seed(28)
calls <- list()
add <- function(kind, fn, ...) calls[[length(calls) + 1L]] <<- list(kind = kind, fn = fn, args = list(...))
rates <- c("confusionMatrix", "ppv", "precision", "npv", "recall", "sensitivity", "tpr", "tnr", "specificity",
           "f1Score", "fScore", "mcc", "kappa")
ranks <- c("auc", "gini")
losses <- c("brier", "logLoss")
errors <- c("mae", "mse", "rmse", "msle", "rmsle")
multi <- c("mauc", "mlogLoss")
both <- function(n) { # outcomes with both classes
  repeat if (length(unique(y <- sample(0:1, n, TRUE))) == 2L) return(as.numeric(y))
}
binary <- function(kind, y, p, cutoff = .5, fns = c(rates, ranks, losses, "ce")) {
  for (fn in fns) {
    if (fn == "fScore") add(kind, fn, y, p, cutoff = cutoff, beta = sample(c(.5, 1, 2, 3.7), 1L))
    else if (fn %in% rates) add(kind, fn, y, p, cutoff = cutoff)
    else if (fn == "ce") add(kind, fn, y, as.numeric(p > cutoff))
    else add(kind, fn, y, p)
  }
}
fine <- function(n) round(runif(n), 6)          # no ties, and never equal to a cutoff with one decimal
coarse <- function(n) sample(0:10, n, TRUE) / 10  # ties
apart <- function(n) c(.03, .97, round(runif(n - 2L), 6))[sample(n)]
for (i in 1:30) {
  n <- sample(4:60, 1L)
  cut <- sample(1:9, 1L) / 10
  binary("plain", both(n), apart(n), cut)
  binary("tied scores", both(n), coarse(n), cut + .05)
  binary("score at the cutoff", both(n), c(cut, coarse(n - 1L))[sample(n)], cut)
}
for (i in 1:5) {
  n <- sample(4:20, 1L)
  for (v in 0:1) binary("one class", rep(v, n), apart(n))
  binary("nothing flagged", both(n), fine(n) / 3)
  binary("everything flagged", both(n), 1 - fine(n) / 3)
  binary("certain", both(n), sample(c(0, 1), n, TRUE))
  binary("one score", both(n), rep(.3, n))
  binary("scores outside 0 to 1", both(n), rnorm(n, 500, 100), 500)
  binary("integers", as.integer(both(n)), sample(300:850, n, TRUE), 600.5, c(rates, ranks, "ce"))
  binary("logical", both(n) == 1, apart(n))
  y <- both(n)
  binary("factor", factor(c("no", "yes")[y + 1]), apart(n))
  binary("text", c("no", "yes")[y + 1], apart(n), fns = ranks)
  binary("classes 1 and 2", y + 1, apart(n))
  y[1L] <- NA
  binary("missing", y, apart(n))
  binary("missing", both(n), c(NA, apart(n - 1L)))
}
binary("empty", numeric(), numeric())
for (n in c(10001L, 50000L, 100000L)) binary("many rows", both(n), runif(n))  # fine() would have ties here
binary("many rows", both(20000L), round(runif(20000L), 2) + .001)
# Options that 1.x accepts but doesn't use.
for (fn in c("auc", "brier", "logLoss")) {
  add("weights", fn, c(0, 1, 0, 1), c(.1, .5, .9, .6), weights = c(2, 3, 1, 1))
  add("unknown option", fn, c(0, 1, 0, 1), c(.1, .5, .9, .6), wieghts = c(2, 3, 1, 1))
}
add("direction", "auc", c(0, 1, 0, 1), c(700, 500, 650, 660), direction = "lower")
add("direction", "gini", c(0, 1, 0, 1), c(700, 500, 650, 660), direction = "lower")
add("beta of zero", "fScore", c(0, 1, 1), c(.1, .8, .3), beta = 0)
add("axis names", "confusionMatrix", c(0, 1, 1), c(.1, .8, .3), use_names = TRUE)
add("continuous outcome", "gini", c(1.5, 2, 3, 4), c(1, 2, 4, 3))
add("more than two classes", "auc", c(0, 1, 2), c(.1, .2, .3))
# Labels.
for (i in 1:10) {
  n <- sample(3:30, 1L)
  a <- sample(c("a", "b", "c"), n, TRUE)
  b <- sample(c("a", "b", "c"), n, TRUE)
  add("numeric labels", "ce", match(a, letters), match(b, letters))
  add("factor labels", "ce", factor(a, c("a", "b", "c")), factor(b, c("a", "b", "c")))
  add("factor labels in another order", "ce", factor(a, c("a", "b", "c")), factor(b, c("c", "a", "b")))
}
# Amounts.
for (i in 1:30) {
  n <- sample(1:60, 1L)
  for (fn in errors) {
    add("amounts", fn, round(rexp(n, .1), 3), round(rexp(n, .1), 3))
    add("signed amounts", fn, rnorm(n), rnorm(n))
  }
}
for (fn in errors) {
  add("whole amounts", fn, 0:9, c(3L, 1L, 4L, 1L, 5L, 9L, 2L, 6L, 5L, 3L))
  add("missing", fn, c(1, NA, 4), c(2, 3, 4))
  add("empty", fn, numeric(), numeric())
  add("missing, na_rm", fn, c(1, NA, 4), c(2, 3, 4), na_rm = TRUE)
}
# Counts. A mean of up to 1 is scored the same in both versions.
for (i in 1:20) {
  n <- sample(2:40, 1L)
  add("means below 1", "logLoss", as.numeric(rpois(n, .5)), runif(n, .01, .99), "poisson")
  add("means above 1", "logLoss", as.numeric(rpois(n, 4)), runif(n, 1.1, 9), "poisson")
}
add("mean of zero", "logLoss", 0, 0, "poisson")
add("mean of zero", "logLoss", 1, 0, "poisson")
# Several classes.
for (i in 1:20) {
  k <- sample(2:5, 1L)
  n <- sample((3 * k):60, 1L)
  lab <- sort(sample(letters, k))
  y <- factor(c(lab, sample(lab, n - k, TRUE))[sample(n)], lab)
  q <- matrix(rexp(n * k), n, dimnames = list(NULL, lab))
  q <- q / rowSums(q)
  mixed <- c(k, seq_len(k - 1L))
  back <- factor(y, rev(lab))
  for (fn in multi) {
    add("columns in order", fn, y, q)
    add("text classes", fn, as.character(y), q)
    add("data frame", fn, y, as.data.frame(q))
    add("columns in another order", fn, y, q[, mixed])
    add("levels in another order", fn, back, q[, rev(lab)])
    add("unnamed columns", fn, y, unname(q))
    add("rows that don’t sum to 1", fn, y, q / 2)
    absent <- as.integer(y) == k
    if (k > 2L) add("class without rows", fn, y[!absent], q[!absent, , drop = FALSE])
  }
}
# One number per row in other forms. predict() and forecasting packages return some of them.
forms <- list("time series" = ts, "one-column matrix" = matrix, "matrix with two rows" = function(x) matrix(x, 2L),
              "one-dimensional array" = array, "as is" = I, "labelled numbers" = function(x) structure(x, label = "x", class = c("labelled", "numeric")))
for (form in names(forms)) for (i in 1:3) {
  f <- forms[[form]]
  n <- 2L * sample(3:20, 1L)
  cut <- sample(1:9, 1L) / 10
  y <- both(n)
  p <- apart(n)
  binary(form, f(y), p, cut)
  binary(form, y, f(p), cut, c(rates, ranks, losses))
  for (fn in errors) add(form, fn, f(round(rexp(n), 3)), f(round(rexp(n), 3)))
  for (fn in errors) add("TRUE and FALSE", fn, y == 1, p > cut)
}
for (fn in c(errors, "f1Score", "auc")) {
  add("dates", fn, c(0, 1, 1), as.Date(c(0, 1, 2)))
  add("times", fn, c(0, 1, 1), as.difftime(c(0, 1, 2), units = "secs"))
  add("integer64", fn, c(0, 1, 1), structure(c(0, 5e-324, 1e-323), class = "integer64"))  # 0, 1 and 2
}
# Fitted models, made once by compare.R and passed to each build.
for (m in names(models)) for (fn in c(ranks, losses, "ce", errors)) {
  calls[[length(calls) + 1L]] <- list(kind = m, fn = fn, args = list(models[[m]]$fit), model = m)
}
