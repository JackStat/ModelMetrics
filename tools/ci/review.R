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
f <- factor(c("no", "yes"), levels = c("no", "yes"))
check("specificity at cutoff", specificity(y, s), 0, 1)
check("MCC at cutoff", mcc(y, s, .5), NaN, 1)
check("kappa at cutoff", kappa(y, s), 0, 1)
check("factor specificity", specificity(f, c(.2, .9)), NaN, 1)
check("reversed factor codes", ce(f, factor(f, levels = rev(levels(f)))), 1, 0)
check("lower score", auc(y, c(800, 500), direction = "lower"), 0, 1)
check("weighted AUC", auc(c(0, 1, 0), c(.1, .5, .9), weights = c(2, 3, 1)), .5, 2/3)
check("Gini ties", gini(c(0, 0, 1, 1), rep(.5, 4)), -1, 0)
check("Gini reversed ties", gini(c(1, 1, 0, 0), rep(.5, 4)), 1, 0)
check("pairwise omission", mse(c(1, NA, 4), c(2, 3, 4), na_rm = TRUE), NA_real_, .5)
check("Poisson mean above 1", logLoss(5, 5, "poisson"), 5.78749174278205, -dpois(5, 5, log = TRUE))
check("Poisson impossible", logLoss(1, 0, "poisson"), -log(1e-15), Inf)
actual <- factor(c("a", "b"), levels = c("a", "b"))
p <- cbind(b = c(.2, .9), a = c(.8, .1))
check("named multiclass AUC", mauc(actual, p)$mauc, 0, 1)
check("named multiclass loss", mlogLoss(actual, p), -mean(log(c(.2, .1))), -mean(log(c(.8, .9))))

models <- jsonlite::read_json("artifacts/review/results.json", simplifyVector = TRUE)$cases
stopifnot(all(c("glm", "randomForest", "glmerMod", "gbm", "rpart", "lm", "rpart_anova",
                "glm_reversed", "glm_omitted", "glm_tied") %in% names(models)))
for (name in names(models)) {
  x <- models[[name]]
  stopifnot(isTRUE(x$labels_match), is.numeric(x$fitted$value))
  legacy <- if (startsWith(name, "glm_")) mean(x$truth != x$score) else x$legacy_calculation
  check(name, x$fitted$value, legacy, x$reference)
}
