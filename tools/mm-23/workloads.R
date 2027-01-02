# Public calls and their inputs. Seeded, so that every library scores the same rows.
workload <- function(n, seed = 9917) {
  set.seed(seed)
  e <- new.env()
  e$z <- runif(n)
  e$y <- as.numeric(runif(n) < .02 + .5 * e$z^2)
  e$p <- e$z
  e$p4 <- round(e$z, 4)
  e$skew <- e$z^8
  e$w <- rexp(n)
  e$count <- rpois(n, 3)
  e$mu <- 6 * e$z
  e$label <- as.integer(e$z > .5)
  e$g <- data.frame(g = sample(100L, n, TRUE))
  k <- 10L
  e$q <- matrix(rexp(n), ncol = k, dimnames = list(NULL, letters[1:k]))
  e$q <- e$q / rowSums(e$q)
  e$class <- factor(sample(letters[1:k], n / k, TRUE), levels = letters[1:k])
  e
}

calls <- list(
  auc = quote(auc(y, p)), auc_grid = quote(auc(y, p4)), auc_skewed = quote(auc(y, skew)),
  auc_weighted = quote(auc(y, p, weights = w)),
  brier = quote(brier(y, p)), brier_weighted = quote(brier(y, p, weights = w)),
  mae = quote(mae(y, p)), rmsle = quote(rmsle(count, mu)), logLoss = quote(logLoss(y, p)),
  logLoss_poisson = quote(logLoss(count, mu, "poisson")),
  ce = quote(ce(y, label)), recall = quote(recall(y, p)),
  recall_weighted = quote(recall(y, p, weights = w)),
  calibration = quote(calibration_table(y, p)), curves = quote(ranking_curves(y, p)),
  gains = quote(gains_table(y, p)), mauc = quote(mauc(class, q)), mlogLoss = quote(mlogLoss(class, q)),
  report = quote(modelMetrics(y, p, c("auc", "brier", "recall", "ece"), type = "probability")),
  report_ks = quote(modelMetrics(y, p, c("auc", "ks"))),
  report_cutoffs = quote(modelMetrics(y, p, c("recall", "precision"), thresholds = 1:99 / 100)),
  report_groups = quote(modelMetrics(y, p, c("auc", "brier", "recall", "ece"), type = "probability", group_by = g)),
  report_groups_ks = quote(modelMetrics(y, p, c("auc", "ks"), group_by = g)))
