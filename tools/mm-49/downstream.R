# Run each version in a fresh R session. Arguments are the ModelMetrics library,
# the downstream package library, and the expected version.
args <- commandArgs(TRUE)
lib <- normalizePath(args[1], mustWork = TRUE)
.libPaths(c(lib, normalizePath(args[2], mustWork = TRUE), .libPaths()))
library(ModelMetrics, lib.loc = lib, warn.conflicts = FALSE)
stopifnot(normalizePath(find.package("ModelMetrics")) == normalizePath(file.path(lib, "ModelMetrics")),
          packageDescription("ModelMetrics")$Version == args[3])
stopifnot(args[3] %in% c("1.2.2.2", "1.2.2.3"))
cat("ModelMetrics", args[3], "\n")
pkgs <- c("Dyn4cast", "RaSEn", "TSPred", "interflex", "preciseTAD",
          "NHSRdatasets", "bigstatsr", "sGMRFmix", "swag")
for (pkg in pkgs) {
  loadNamespace(pkg)
  cat(pkg, packageDescription(pkg)$Version, "loaded\n")
}
check <- function(name, actual, expected) {
  cat(sprintf("%-30s %.12g\n", name, actual))
  stopifnot(isTRUE(all.equal(as.numeric(actual), as.numeric(expected), tolerance = 1e-12)))
}
# Binary example with two independent errors. Dyn4cast computes AUC before CE.
d <- data.frame(x = rep(0:1, each = 4), y = c(0, 0, 0, 1, 0, 1, 1, 1))
fit <- glm(y ~ x, data = d, family = binomial())
out <- Dyn4cast::MLMetrics(d, d$y, fit, 2, "Log", "GLM", .5, "Binary")
check("Dyn4cast fitted CE", out[["Classification Error"]], if (args[3] == "1.2.2.2") 1 else .25)
cat("Fitted row IDs retained", identical(names(fit$fitted.values), rownames(d)), "\n")
if (args[3] == "1.2.2.3") stopifnot(identical(names(fit$fitted.values), rownames(d)))
# Exercise the bindings imported by consumers, with independent scalar answers.
binding <- function(pkg, fun) get(fun, envir = parent.env(asNamespace(pkg)), inherits = FALSE)
p <- rep(c(.25, .75), each = 4)
y <- d$y
check("RaSEn AUC", binding("RaSEn", "auc")(y, p), .75)
check("TSPred RMSE", TSPred::RMSE_eval()$func(y, p), sqrt(mean((y - p)^2)))
check("interflex log loss", binding("interflex", "logLoss")(y, p),
      -mean(ifelse(y == 1, log(p), log1p(-p))))
check("preciseTAD MCC", binding("preciseTAD", "mcc")(y, p, .5), .5)
for (formula in list(Death ~ Age + LOS, Death ~ Age * LOS)) {
  f <- glm(formula, data = NHSRdatasets::LOS_model, family = binomial())
  score <- predict(f, type = "response")
  r <- rank(score)
  pos <- f$y == 1
  n <- sum(pos)
  check("NHSRdatasets GLM AUC", auc(f), (sum(r[pos]) - n * (n + 1) / 2) / (n * sum(!pos)))
}
check("bigstatsr inverse AUC", bigstatsr::AUC(1 - p, y), auc(y, 1 - p))
check("sGMRFmix vignette AUC", auc(y, p), .75)
# swag declares a Suggests dependency with no direct call in the scanned sources.
stopifnot(is.function(swag::swagControl))
cat("swag namespace and control export available\n")
