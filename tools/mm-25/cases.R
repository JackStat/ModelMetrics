# Workloads for every build. Inputs are seeded, and each answer comes from a
# direct formula in base R that shares no code with the packages.
routine <- c(1e3, 1e4, 1e5, 1e6)
headline <- c(routine, 5e6)
# 1e7 and 1e8 rows are for one dedicated run, and only on request.
dedicated <- c(headline, 1e7, 1e8)

make_inputs <- function(n, seed = 2501) {
  RNGkind("Mersenne-Twister", "Inversion", "Rejection")
  set.seed(seed)
  e <- new.env()
  e$uniform <- runif(n)
  event <- function(rate) as.numeric(runif(n) < 2 * rate * e$uniform)
  e$y <- event(.2)
  if (n > 5e6) return(e)
  e$skewed <- e$uniform^8
  e$four_decimals <- round(e$uniform, 4)
  e$integers <- floor(e$uniform * 1001)
  if (n > 1e6) return(e)
  for (rate in c(.001, .01, .5)) {
    y <- event(rate)
    y[1:2] <- 0:1
    e[[paste0("y_", rate)]] <- y
  }
  e$y_integer <- as.integer(e$y)
  rows <- order(e$uniform, method = "radix")
  e$sorted <- e$uniform[rows]
  e$y_sorted <- e$y[rows]
  e$reversed <- rev(e$sorted)
  e$y_reversed <- rev(e$y_sorted)
  e$identical <- rep(.3, n)
  e$label <- as.integer(e$uniform > .5)
  e$count <- rpois(n, 3)
  e$mean <- 6 * e$uniform + .01
  e$amount <- rexp(n)
  e$estimate <- e$amount * exp(rnorm(n, sd = .2))
  e$gap <- replace(e$uniform, sample(n, n / 100), NA)
  e$vintage <- sample(as.integer(min(100, n / 50)), n, TRUE)
  e$thin <- sample(as.integer(n / 20), n, TRUE)
  e$fold <- sample(10L, n, TRUE)
  for (k in c(2, 10, 100)) if (n * k <= 1e7) {
    q <- matrix(rexp(n * k), ncol = k, dimnames = list(NULL, sprintf("c%03d", seq_len(k))))
    e[[paste0("q", k)]] <- q / rowSums(q)
    e[[paste0("class", k)]] <- factor(sample(c(colnames(q), sample(colnames(q), n - k, TRUE))), levels = colnames(q))
  }
  e
}

# Average ranks from one ordering, with ties spread over their run.
mean_ranks <- function(x) {
  rows <- order(x, method = "radix")
  run <- rle(x[rows])$lengths
  last <- cumsum(as.numeric(run))
  out <- numeric(length(x))
  out[rows] <- rep.int(last - (run - 1) / 2, run)
  out
}
area <- function(y, x) {
  hit <- y == 1
  n1 <- sum(hit)
  n0 <- length(y) - n1
  if (!n1 || !n0) return(NA_real_)
  # Centre the ranks first, so that the sum stays small.
  (sum(mean_ranks(x)[hit] - (length(y) + 1) / 2) / n1 / n0) + .5
}
cells <- function(y, x, cut = .5) {
  0 + c(tn = sum(y == 0 & x <= cut), fp = sum(y == 0 & x > cut), fn = sum(y == 1 & x <= cut), tp = sum(y == 1 & x > cut))
}
cuts <- seq(.01, .99, by = .01)
# Counts for every fold and cutoff, one call of `f` each.
sweep_folds <- function(f, y, x, fold) {
  do.call(rbind, lapply(split(seq_along(y), fold), function(i)
    t(vapply(cuts, function(cut) as.numeric(f(y[i], x[i], cut)), numeric(4)))))
}
by_group <- function(y, x, g) unname(vapply(split(seq_along(y), g), function(i) area(y[i], x[i]), 0))
by_class <- function(class, q) {
  each <- vapply(seq_len(ncol(q)), function(j) area(as.numeric(as.integer(class) == j), q[, j]), 0)
  c(mean(each), each)
}

# `old` runs on both 1.x builds and `new` on the candidate. They are the same
# call unless 2.0 has one call for what took a loop. `want` is the answer.
case <- function(call, want, new = call, sizes = routine) list(old = call, new = new, want = want, sizes = sizes)
ranking <- function(y, x, sizes = routine) {
  y <- as.name(y); x <- as.name(x)
  case(bquote(auc(.(y), .(x))), bquote(area(.(y), .(x))), sizes = sizes)
}
decision <- function(call, want) case(call, bquote(with(as.list(cells(y, uniform)), .(want))))
cases <- list(
  auc_uniform = ranking("y", "uniform", dedicated),
  auc_skewed = ranking("y", "skewed", headline),
  auc_four_decimals = ranking("y", "four_decimals", headline),
  auc_integers = ranking("y", "integers", headline),
  auc_sorted = ranking("y_sorted", "sorted"),
  auc_reversed = ranking("y_reversed", "reversed"),
  auc_identical = ranking("y", "identical"),
  auc_events_0.1pct = ranking("y_0.001", "uniform"),
  auc_events_1pct = ranking("y_0.01", "uniform"),
  auc_events_50pct = ranking("y_0.5", "uniform"),
  auc_integer_labels = ranking("y_integer", "uniform"),
  auc_drop_missing = case(quote({ keep <- !is.na(gap); auc(y[keep], gap[keep]) }),
                          quote(area(y[!is.na(gap)], gap[!is.na(gap)])), quote(auc(y, gap, na_rm = TRUE))),
  auc_100_groups = case(quote(vapply(split(seq_along(y), vintage), function(i) auc(y[i], uniform[i]), 0)),
                        quote(by_group(y, uniform, vintage)),
                        quote({ z <- modelMetrics(y, uniform, "auc", group_by = data.frame(g = vintage))$summary; z$auc[order(z$g)] })),
  auc_groups_of_20 = case(quote(suppressWarnings(vapply(split(seq_along(y), thin), function(i) auc(y[i], uniform[i]), 0))),
                          quote(by_group(y, uniform, thin)),
                          quote({ z <- modelMetrics(y, uniform, "auc", group_by = data.frame(g = thin))$summary; z$auc[order(z$g)] }),
                          sizes = routine[1:3]),
  sweep_99_cutoffs_10_folds = case(quote(sweep_folds(confusionMatrix, y, uniform, fold)),
    quote(sweep_folds(cells, y, uniform, fold)),
    quote({ z <- modelMetrics(y, uniform, "recall", group_by = data.frame(g = fold), thresholds = cuts)$details$thresholds
            as.matrix(z[order(z$g, z$cutoff), c("tn", "fp", "fn", "tp")]) }), sizes = routine[1:3]),
  gini = case(quote(gini(y, uniform)), quote(2 * area(y, uniform) - 1)),
  auc_and_gini = case(quote(c(auc(y, uniform), gini(y, uniform))),
                      quote(c(area(y, uniform), 2 * area(y, uniform) - 1)),
                      quote(unlist(modelMetrics(y, uniform, c("auc", "gini"))$summary[c("auc", "gini")]))),
  brier = case(quote(brier(y, uniform)), quote(mean((y - uniform)^2)), sizes = dedicated),
  logLoss = case(quote(logLoss(y, uniform)), quote(-mean(log(ifelse(y == 1, uniform, 1 - uniform)))), sizes = dedicated),
  logLoss_poisson = case(quote(logLoss(count, mean, "poisson")), quote(-mean(dpois(count, mean, log = TRUE)))),
  mae = case(quote(mae(amount, estimate)), quote(mean(abs(amount - estimate)))),
  mse = case(quote(mse(amount, estimate)), quote(mean((amount - estimate)^2))),
  rmse = case(quote(rmse(amount, estimate)), quote(sqrt(mean((amount - estimate)^2)))),
  msle = case(quote(msle(amount, estimate)), quote(mean((log1p(amount) - log1p(estimate))^2))),
  rmsle = case(quote(rmsle(amount, estimate)), quote(sqrt(mean((log1p(amount) - log1p(estimate))^2)))),
  confusionMatrix = case(quote(confusionMatrix(y, uniform)), quote(cells(y, uniform)[c("tn", "fp", "fn", "tp")])),
  ce = case(quote(ce(y, label)), quote(mean(y != label))),
  recall = decision(quote(recall(y, uniform)), quote(tp / (tp + fn))),
  specificity = decision(quote(specificity(y, uniform)), quote(tn / (tn + fp))),
  precision = decision(quote(precision(y, uniform)), quote(tp / (tp + fp))),
  npv = decision(quote(npv(y, uniform)), quote(tn / (tn + fn))),
  f1Score = decision(quote(f1Score(y, uniform)), quote(2 * tp / (2 * tp + fp + fn))),
  fScore = decision(quote(fScore(y, uniform, beta = 2)), quote(5 * tp / (5 * tp + fp + 4 * fn))),
  mcc = decision(quote(mcc(y, uniform, .5)),
                 quote((tp * tn - fp * fn) / exp(sum(log(c(tp + fp, tp + fn, tn + fp, tn + fn))) / 2))),
  kappa = decision(quote(kappa(y, uniform)),
                   quote(2 * (tp * tn - fp * fn) / ((tp + fp) * (fp + tn) + (tp + fn) * (fn + tn)))),
  all_decisions = case(quote(c(recall(y, uniform), specificity(y, uniform), precision(y, uniform), npv(y, uniform),
                               f1Score(y, uniform), mcc(y, uniform, .5), kappa(y, uniform))),
                       quote(with(as.list(cells(y, uniform)), c(tp / (tp + fn), tn / (tn + fp), tp / (tp + fp), tn / (tn + fn),
                         2 * tp / (2 * tp + fp + fn), (tp * tn - fp * fn) / exp(sum(log(c(tp + fp, tp + fn, tn + fp, tn + fn))) / 2),
                         2 * (tp * tn - fp * fn) / ((tp + fp) * (fp + tn) + (tp + fn) * (fn + tn))))),
                       quote(unlist(modelMetrics(y, uniform, c("recall", "specificity", "precision", "npv", "f1Score", "mcc", "kappa"))$summary[-(1:3)]))))
for (k in c(2, 10, 100)) {
  class <- as.name(paste0("class", k)); q <- as.name(paste0("q", k))
  sizes <- routine[routine * k <= 1e7]
  cases[[paste0("mauc_", k, "_classes")]] <- case(bquote(mauc(.(class), .(q))), bquote(by_class(.(class), .(q))), sizes = sizes)
  cases[[paste0("mlogLoss_", k, "_classes")]] <- case(bquote(mlogLoss(.(class), .(q))),
    bquote(-mean(log(.(q)[cbind(seq_along(.(class)), as.integer(.(class)))]))), sizes = sizes)
}
