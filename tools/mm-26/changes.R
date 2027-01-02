# Calls whose result or default differs between CRAN 1.2.2.2 and 2.0. The
# migration article runs them in 2.0 and takes the old results from old.tsv.
#
# `old` is the call as 1.x users wrote it, and `new` adds the calls that replace
# it or bring back the earlier rule. Every call only needs base R.
changes <- list(
  cutoff = list(
    list("specificity(c(0, 1), c(.5, .9))", "specificity(c(0, 1), c(.5, .9), inclusive = TRUE)"),
    list("mcc(c(0, 1, 1), c(.5, .9, .2), .5)", "mcc(c(0, 1, 1), c(.5, .9, .2), .5, inclusive = TRUE)"),
    list("kappa(c(0, 1), c(.5, .9))", "kappa(c(0, 1), c(.5, .9), inclusive = TRUE)")),
  undefined = list(
    list("precision(c(0, 1), c(.1, .2))"), list("npv(c(0, 1), c(.8, .9))"), list("f1Score(c(0, 0), c(.2, .3))"), list("f1Score(c(0, 0), c(.2, .8))"),
    list("recall(c(0, 0), c(.2, .3))"), list("auc(c(0, 0), c(.1, .2))"), list("brier(numeric(), numeric())")),
  labels = list(
    list('specificity(factor(c("no", "yes")), c(.2, .9))'),
    list('auc(c("Good", "bad"), c(.1, .9))', 'auc(c("Good", "bad"), c(.1, .9), event = "bad")'),
    list("auc(c(1, 2), c(.2, .9))", "auc(c(1, 2), c(.2, .9), event = 2)"),
    list('ce(factor("a"), factor("a", levels = c("b", "a")))')),
  gini = list(
    list("gini(c(0, 0, 1, 1), rep(.5, 4))"), list("gini(c(1, 1, 0, 0), rep(.5, 4))")),
  missing = list(
    list("mse(c(1, NA, 4), c(2, 3, 4))", "mse(c(1, NA, 4), c(2, 3, 4), na_rm = TRUE)"),
    list("auc(c(0, 1, 1), c(.2, NA, .9))", "auc(c(0, 1, 1), c(.2, NA, .9), na_rm = TRUE)")),
  ignored = list(
    list('auc(c(0, 1), c(800, 500), direction = "lower")'),
    list("auc(c(0, 1, 0), c(.1, .5, .9), weights = c(2, 3, 1))"),
    list("auc(c(0, 1), c(.1, .9), wieghts = c(2, 3))")),
  invalid = list(
    list("brier(c(0, 1), c(-.1, 1.1))"), list("logLoss(c(0, 1), c(-.1, 1.1))"), list("msle(-.5, 0)"),
    list("fScore(c(0, 1), c(.1, .8), beta = 0)", "precision(c(0, 1), c(.1, .8))"),
    list("gini(c(1.5, 2, 3), c(1, 2, 3))"),
    list('mae(as.Date("2026-01-01"), as.Date("2026-01-03"))', 'mae(0, as.numeric(as.Date("2026-01-03") - as.Date("2026-01-01")))')),
  poisson = list(
    list('logLoss(5, 5, "poisson")'), list('logLoss(0, 0, "poisson")'), list('logLoss(1, 0, "poisson")')),
  multiclass = list(
    list('mauc(c("a", "b"), cbind(b = c(.2, .9), a = c(.8, .1)))$mauc'),
    list('mlogLoss(c("a", "b"), cbind(b = c(.2, .9), a = c(.8, .1)))'),
    list('mlogLoss(c("a", "b"), cbind(c(.8, .1), c(.2, .9)))', 'mlogLoss(c("a", "b"), cbind(c(.8, .1), c(.2, .9)), classes = c("a", "b"))'),
    list('mlogLoss(c("a", "b"), cbind(a = c(.4, .05), b = c(.1, .45)))'),
    list('mauc(c("a", "b"), cbind(a = c(.8, .1), b = c(.2, .9)))$auc')),
  models = list(
    list("ce(glm(y ~ x, binomial(), d))"), list("ce(lm(y ~ x, d))", "ce(d$y, as.integer(fitted(lm(y ~ x, d)) > .5))"),
    list("logLoss(glm(n ~ x, poisson(), d))"), list("logLoss(rpart::rpart(factor(y) ~ x, d, minsplit = 2))")),
  names = list(
    list("confusionMatrix(c(0, 1), c(.5, .9), use_names = TRUE)")))

# The data behind the calls with a model. Rows 4 and 5 are on the wrong side.
d <- data.frame(x = rep(0:1, each = 4), y = c(0, 0, 0, 1, 0, 1, 1, 1), n = c(0, 1, 2, 1, 3, 4, 2, 7))

# A call's result on one line, as a reader would see it. Errors come back as text.
result <- function(code) {
  warned <- FALSE
  z <- tryCatch(withCallingHandlers(eval(parse(text = code), list2env(list(d = d), parent = globalenv())),
    warning = function(w) { warned <<- TRUE; invokeRestart("muffleWarning") }),
    error = function(e) structure(gsub("[[:space:]]+", " ", conditionMessage(e)), class = "failure"))
  if (inherits(z, "failure")) return(paste("Error:", z))
  text <- if (is.matrix(z)) paste(z, collapse = ", ") else format(signif(z, 4), trim = TRUE, drop0trailing = TRUE)
  if (length(names(z))) text <- paste(names(z), "=", text)
  paste0(paste(text, collapse = ", "), if (is.matrix(z) && !is.null(dimnames(z))) " with labels", if (warned) " with a warning")
}

# One section as a Markdown table. Replacements have no result in 1.x.
show_changes <- function(section, old) {
  cell <- function(x) gsub("|", "\\|", x, fixed = TRUE)
  rows <- unlist(lapply(changes[[section]], function(x) {
    was <- old$result[match(x[[1]], old$call)]
    stopifnot(length(was) == 1L, !is.na(was))
    now <- vapply(x, result, "")
    if (identical(was, now[[1]])) stop("Same result in both versions: ", x[[1]])
    sprintf("| `%s` | %s | %s |", unlist(x), c(cell(was), rep("", length(x) - 1L)), cell(now))
  }))
  cat("| Call | 1.2.2.2 | 2.0 |", "|:---|:---|:---|", rows, "", sep = "\n")
}
