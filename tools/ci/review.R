# Run from the repository root after build.R. Keep optional models outside R CMD check.
lib <- normalizePath("artifacts/library", mustWork = TRUE)
library(ModelMetrics, lib.loc = lib, warn.conflicts = FALSE)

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
