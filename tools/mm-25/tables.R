# The tables of the README and the performance article, from the evidence files.
# Usage: Rscript tools/mm-25/tables.R          print them
#        Rscript tools/mm-25/tables.R check    stop if either page shows other numbers
check <- identical(commandArgs(TRUE), "check")
here <- "tools/mm-25/evidence"
get <- function(machine, file) {
  path <- file.path(here, machine, paste0(file, ".tsv"))
  if (file.exists(path)) read.delim(path, quote = "", na.strings = "NA", stringsAsFactors = FALSE)
}
machines <- c("Apple M1 Max" = "m1-max", "Linux" = "linux", "Windows" = "windows", "Intel Mac" = "macos-intel")
ms <- function(x) ifelse(x >= 100, sprintf("%.0f", x), ifelse(x >= 10, sprintf("%.1f", x), ifelse(x >= .1, sprintf("%.2f", x), sprintf("%.3f", x))))
times <- function(x) sprintf(ifelse(x >= 10, "%.0f", ifelse(x < 1, "%.2f", "%.1f")), x)
comma <- function(x) format(x, big.mark = ",", scientific = FALSE, trim = TRUE)
lines <- character()
show <- function(title, head, body) {
  rows <- c(paste0("| ", paste(head, collapse = " | "), " |"), apply(body, 1, function(x) paste0("| ", paste(x, collapse = " | "), " |")))
  cat("\n", title, "\n", sep = ""); writeLines(rows)
  lines <<- c(lines, rows)
}

s <- get("m1-max", "summary")
s <- s[s$threads == "one", ]
pick <- function(case, n = 1e6, d = s) { z <- d[d$rows == n, ]; z[match(case, z$case), ] }
calls <- c(auc_uniform = "`auc()`", auc_skewed = "`auc()`, very uneven scores", auc_four_decimals = "`auc()`, four decimal places",
           auc_reversed = "`auc()`, scores in falling order", auc_100_groups = "`auc()` in 100 groups", gini = "`gini()`",
           confusionMatrix = "`confusionMatrix()`", f1Score = "`f1Score()`", all_decisions = "Seven rates at one cutoff",
           brier = "`brier()`", logLoss = "`logLoss()`", logLoss_poisson = "`logLoss()`, Poisson", rmse = "`rmse()`", mae = "`mae()`", msle = "`msle()`",
           mauc_10_classes = "`mauc()`, ten classes", mlogLoss_10_classes = "`mlogLoss()`, ten classes", mlogLoss_2_classes = "`mlogLoss()`, two classes")
z <- pick(names(calls))
show("One million rows, ms", c("Call", "1.2.2.2", "2.0", "Times as fast"),
     cbind(calls, ms(z$cran_ms), ms(z$candidate_ms), times(z$times_cran)))

groups <- list("AUC, continuous scores" = c("auc_uniform", "auc_skewed", "auc_events_0.1pct", "auc_events_1pct", "auc_events_50pct", "auc_integer_labels"),
  "AUC, repeated scores" = c("auc_four_decimals", "auc_integers", "auc_identical"), "AUC, scores in order" = c("auc_sorted", "auc_reversed"),
  "Gini, alone or with AUC" = c("gini", "auc_and_gini"), "Counts and rates at a cutoff" = c("confusionMatrix", "recall", "specificity", "precision", "npv", "mcc", "kappa"),
  "F1 and F scores" = c("f1Score", "fScore"), "Classification error" = "ce", "Brier score" = "brier", "Log loss, binary" = "logLoss", "Log loss, Poisson" = "logLoss_poisson",
  "MAE, MSE and RMSE" = c("mae", "mse", "rmse"), "MSLE and RMSLE" = c("msle", "rmsle"),
  "Multiclass AUC" = grep("^mauc", unique(s$case), value = TRUE), "Multiclass log loss" = grep("^mlogLoss", unique(s$case), value = TRUE))
sizes <- c(1e3, 1e4, 1e5, 1e6)
range_of <- function(cases, n, d = s) {
  x <- d$times_cran[d$case %in% cases & d$rows == n]
  if (!length(x)) return("")
  paste(unique(times(range(x))), collapse = "–")
}
show("Times as fast as 1.2.2.2, by rows", c("Metrics", comma(sizes)),
     t(vapply(names(groups), function(g) c(g, vapply(sizes, function(n) range_of(groups[[g]], n), "")), character(5))))

have <- machines[vapply(machines, function(m) !is.null(get(m, "summary")), NA)]
few <- c(auc_uniform = "`auc()`", auc_four_decimals = "`auc()`, four decimal places", gini = "`gini()`", confusionMatrix = "`confusionMatrix()`",
         brier = "`brier()`", logLoss = "`logLoss()`", rmse = "`rmse()`", mauc_10_classes = "`mauc()`, ten classes", mlogLoss_10_classes = "`mlogLoss()`, ten classes")
by_machine <- lapply(have, function(m) { d <- get(m, "summary"); d[d$threads == "one", ] })
show("One million rows by machine, ms in 1.2.2.2 and 2.0", c("Call", names(have)),
     cbind(few, vapply(by_machine, function(d) { z <- pick(names(few), d = d); paste(ms(z$cran_ms), "→", ms(z$candidate_ms)) }, character(length(few)))))
show("Overall", c("Times as fast, all calls", names(have)),
     t(vapply(c(1e3, 1e5, 1e6), function(n) c(paste("Median at", comma(n), "rows"), vapply(by_machine, function(d) times(median(d$times_cran[d$rows == n])), "")),
              character(length(have) + 1))))

p <- get("m1-max", "peak")
m <- tapply(p$bytes, p[c("call", "build")], median) / 1e6
named <- c(none = "Data only", auc = "`auc()`", gini = "`gini()`", brier = "`brier()`", recall = "`recall()`", logLoss = "`logLoss()`", none_2_classes = "Data only, two classes",
           mlogLoss_2_classes = "`mlogLoss()`, two classes", none_10_classes = "Data only, ten classes", mauc_10_classes = "`mauc()`, ten classes", mlogLoss_10_classes = "`mlogLoss()`, ten classes")
show("Peak memory of the R process, MB", c("Peak memory, MB", "1.2.2.2", "2.0"), cbind(named, sprintf("%.0f", m[names(named), "cran"]), sprintf("%.0f", m[names(named), "candidate"])))

tasks <- c(auc = "AUC", partial_auc = "Partial AUC", roc_points = "ROC points", logLoss = "Log loss", brier = "Brier score", rmse = "RMSE",
           seven_decisions = "Seven rates at one cutoff", auc_100_groups = "AUC in 100 groups", auc_weighted = "Weighted AUC", average_precision = "Average precision",
           mlogLoss_10_classes = "Log loss, ten classes", mauc_10_classes = "Multiclass AUC, ten classes")
against <- function(machine, packages, n = 1e6) {
  t <- get(machine, "tasks"); t <- t[t$rows == n & t$status == "agrees", ]
  cell <- function(task, route) { x <- t$ms[t$task == task & t$route == route]; if (length(x)) ms(x) else "" }
  body <- t(vapply(names(tasks), function(k) c(tasks[[k]], vapply(c("ModelMetrics", packages), function(r) cell(k, r), "")), character(length(packages) + 2)))
  body <- body[apply(body[, -(1:2), drop = FALSE] != "", 1, any), , drop = FALSE]
  show(paste("Other packages on", machine), c("One million rows, ms", "ModelMetrics 2.0", packages), body)
}
against("m1-max", c("Metrics", "pROC", "ROCR", "caret"))
if (!is.null(get("linux", "tasks"))) against("linux", "yardstick")

t <- get("m1-max", "tasks")
reports <- c(report_auc_alone = "AUC alone", report_discrimination = "AUC, Gini, KS and average precision", report_nine_metrics = "Nine metrics",
             report_curves_and_gains = "AUC with curves, gains and deciles", report_ten_classes = "AUC and log loss for ten classes")
r <- function(task, route, n) ms(t$ms[t$task == task & t$route == route & t$rows == n])
show("One report or separate calls", c("Report, ms", "1,000 rows: one report", "separate calls", "1,000,000 rows: one report", "separate calls"),
     t(vapply(names(reports), function(k) c(reports[[k]], r(k, "combined", 1e3), r(k, "separate", 1e3), r(k, "combined", 1e6), r(k, "separate", 1e6)), character(5))))

w <- get("m1-max", "sweep")
show("Sweep", c("500 rows, ten folds, 99 cutoffs", "ms"), cbind(w$route, ms(w$ms)))

for (m in have) {
  d <- get(m, "summary"); k <- get(m, "tasks")
  cat("\n", m, ": ", nrow(d), " comparisons, largest gap ", max(d$candidate_gap), ", different answers ", sum(d$candidate != "agrees"),
      ", needs review ", sum(nzchar(d$review) & !is.na(d$review)), ", routes that differ or fail ", sum(!k$status %in% c("agrees", "not installed")), "\n", sep = "")
  stopifnot(d$candidate == "agrees", d$candidate_gap <= 1e-12)
}
if (check) {
  pages <- unlist(lapply(c("tools/mm-25/README.md", "vignettes/articles/performance.Rmd"), readLines, encoding = "UTF-8"))
  missing <- setdiff(lines, pages)
  if (length(missing)) stop("Not on either page:\n", paste(missing, collapse = "\n"), call. = FALSE)
  cat(length(lines), "table rows match the evidence\n")
}
