# Call the functions through which a package uses ModelMetrics, with known answers.
# Usage: Rscript tools/mm-28/probe.R LIB PACKAGE. Based on the MM-49 probe.
arg <- commandArgs(TRUE)
lib <- normalizePath(arg[1L], mustWork = TRUE)
pkg <- arg[2L]
.libPaths(c(lib, .libPaths()))
invisible(loadNamespace("ModelMetrics", lib.loc = lib))
stopifnot(normalizePath(getNamespaceInfo("ModelMetrics", "path")) == file.path(lib, "ModelMetrics"))
version <- as.character(packageVersion("ModelMetrics"))
suppressPackageStartupMessages(invisible(loadNamespace(pkg)))
stopifnot(normalizePath(getNamespaceInfo("ModelMetrics", "path")) == file.path(lib, "ModelMetrics"))
cat("\n", pkg, " ", as.character(packageVersion(pkg)), " with ModelMetrics ", version, "\n", sep = "")
failed <- FALSE
check <- function(name, expr, expected) {
  value <- tryCatch(expr, error = function(e) conditionMessage(e))
  ok <- is.numeric(value) && isTRUE(all.equal(as.numeric(value), as.numeric(expected), tolerance = 1e-12))
  cat(sprintf("  %-34s %-14s %s\n", name, if (is.numeric(value)) format(value, digits = 10) else value,
              if (ok) "right" else paste("expected", format(expected, digits = 10))))
  if (!ok) failed <<- TRUE
}
# What the package imported, which is this build's function.
binding <- function(fun) get(fun, envir = parent.env(asNamespace(pkg)), inherits = FALSE)
d <- data.frame(x = rep(0:1, each = 4), y = c(0, 0, 0, 1, 0, 1, 1, 1))
y <- d$y
p <- rep(c(.25, .75), each = 4)
switch(pkg,
  Dyn4cast = {
    fit <- glm(y ~ x, data = d, family = binomial())
    result <- Dyn4cast::MLMetrics(d, d$y, fit, 2, "Log", "GLM", .5, "Binary")
    check("classification error of a fit", result[["Classification Error"]], .25)
    # Its own example scores a linear model of counts. Five results need a yes or no outcome.
    counts <- get(load(system.file("data", "Data.rda", package = pkg)))
    fit <- lm(states ~ splines::bs(sequence, knots = c(30, 115)), data = counts)
    five <- c("Log Loss", "Mean Log Loss", "Precision", "Recall", "Brier score", "GINI Coefficient")
    result <- tryCatch(suppressWarnings(Dyn4cast::MLMetrics(counts, counts$states, fit, 2, "Linear", "LM", 0, "Number")), error = conditionMessage)
    cat("  its example with lm():", if (is.character(result)) result else paste0(intersect(five, names(result)), " ", unlist(result[intersect(five, names(result))]), collapse = ", "), "\n")
  },
  RaSEn = check("auc", binding("auc")(y, p), .75),
  TSPred = check("rmse", TSPred::RMSE_eval()$func(y, p), sqrt(mean((y - p)^2))),
  interflex = check("logLoss", binding("logLoss")(y, p), -mean(ifelse(y == 1, log(p), log1p(-p)))),
  preciseTAD = check("mcc", binding("mcc")(y, p, .5), .5),
  NHSRdatasets = for (formula in list(Death ~ Age + LOS, Death ~ Age * LOS)) {
    f <- glm(formula, data = NHSRdatasets::LOS_model, family = binomial())
    r <- rank(predict(f, type = "response"))
    event <- f$y == 1
    n <- sum(event)
    check("auc of a fit", ModelMetrics::auc(f), (sum(r[event]) - n * (n + 1) / 2) / (n * sum(!event)))
  },
  bigstatsr = check("auc against AUC()", ModelMetrics::auc(y, 1 - p), suppressWarnings(bigstatsr::AUC(1 - p, y))),
  sGMRFmix = check("auc", ModelMetrics::auc(y, p), .75),
  cat("  no call recorded for this package\n"))
if (failed) cat("  A result differs from the reference\n")
if (failed && !startsWith(version, "1.2.")) quit(status = 1L)
