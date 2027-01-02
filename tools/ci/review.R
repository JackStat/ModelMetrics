# Run from the repository root after build.R. Keep optional models outside R CMD check.
lib <- normalizePath("artifacts/library", mustWork = TRUE)
library(ModelMetrics, lib.loc = lib, warn.conflicts = FALSE)

# Distinguish known discrepancies from unexpected changes. Move repaired cases
# into the ordinary suite with only the correct expectation as each fix lands.
check <- function(name, value, legacy, target) {
  matches <- function(x) isTRUE(all.equal(value, x, tolerance = 1e-12, check.attributes = FALSE))
  status <- if (matches(target)) "matches" else if (matches(legacy)) "known" else "unexpected"
  cat(sprintf("%-25s %-11s observed %.12g   target %.12g\n", name, status, value, target))
  if (status == "unexpected") stop("Review changed behavior for ", name)
}

y <- c(0, 1)
s <- c(.5, .9)
check("specificity at cutoff", specificity(y, s), 0, 1)
check("MCC at cutoff", mcc(y, s, .5), NaN, 1)
check("kappa at cutoff", kappa(y, s), 0, 1)
check("Gini ties", gini(c(0, 0, 1, 1), rep(.5, 4)), -1, 0)
check("Gini reversed ties", gini(c(1, 1, 0, 0), rep(.5, 4)), 1, 0)
# Input, weight, Poisson and column-order regressions are required to pass
# in tests/testthat/test-inputs.R, with no legacy fallback.

# Fitted CE now requires the corrected result or a model-specific rejection.
check_rejection <- function(name, value, pattern) {
  if (is.list(value) && is.character(value$error) && length(value$error) == 1L &&
      grepl(pattern, value$error, ignore.case = TRUE)) {
    cat(sprintf("%-25s matches     rejected unsupported model\n", name))
  } else {
    stop("Expected an unsupported-model error for ", name, ", got ", toString(value))
  }
}

report <- jsonlite::read_json("artifacts/review/results.json", simplifyVector = TRUE)
models <- report$cases
stopifnot(all(c("glm", "randomForest", "glmerMod", "gbm", "rpart", "lm", "rpart_anova",
                "glm_reversed", "glm_omitted", "glm_tied") %in% names(models)))
for (name in names(models)) {
  x <- models[[name]]
  stopifnot(isTRUE(x$labels_match))
  if (name %in% c("lm", "rpart_anova")) {
    pattern <- if (name == "lm") "\\blm\\b|linear model" else "classification tree|regression tree"
    check_rejection(name, x$fitted$value, pattern)
    next
  }
  stopifnot(isTRUE(x$fitted_match))
  cat(sprintf("%-25s matches     fitted %.12g   reference %.12g\n",
              name, x$fitted$value, x$reference))
}
families <- report$family_checks
check_rejection("Poisson glm", families$poisson$observed$value, "binomial|poisson")
check_rejection("Gaussian glm", families$gaussian$value, "binomial|gaussian")
