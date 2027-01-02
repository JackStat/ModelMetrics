# Run from the root after building and installing the source archive.
lib <- normalizePath("artifacts/library", mustWork = TRUE)
library(ModelMetrics, lib.loc = lib, warn.conflicts = FALSE)
stopifnot(normalizePath(find.package("ModelMetrics")) == file.path(lib, "ModelMetrics"))
same <- function(a, b, tol = 1e-10)
  stopifnot(identical(unname(is.na(a)), unname(is.na(b))),
            isTRUE(all.equal(unname(a[!is.na(a)]), unname(b[!is.na(b)]), tolerance = tol)))

fixtures <- jsonlite::read_json("tools/mm-02/fixtures.json")
names(fixtures) <- vapply(fixtures, function(f) f$id, "")
f <- fixtures$two_vintages
key <- data.frame(vintage = unlist(f$input$group))
z <- modelMetrics(unlist(f$input$y), unlist(f$input$x), "auc", group_by = key, details = "overall")
same(z$summary$auc, c(f$expected$auc_A, f$expected$auc_B))
same(z$details$overall$auc, c(f$expected$auc, 1, 1))
# Weighted and zero-weight fixtures, each repeated as two groups.
for (id in c("weighted", "zero_weight")) {
  f <- fixtures[[id]]
  want <- vapply(f$expected, function(v) if (is.null(v)) NA_real_ else as.numeric(v), 0)
  n <- length(f$input$y)
  z <- modelMetrics(rep(unlist(f$input$y), 2), rep(unlist(f$input$x), 2), names(want),
                    weights = rep(unlist(f$input$w), 2), type = "probability",
                    group_by = data.frame(copy = rep(c("x", "y"), each = n)))
  for (g in 1:2) same(unlist(z$summary[g, names(want)]), want)
}
cat("two_vintages, weighted and zero_weight matched in every group\n")

# The omission example in tools/mm-02/examples.md.
z <- modelMetrics(c(0, 1, 1, 0, 1, 1), c(.1, .8, NA, .2, .6, .7), c("brier", "auc"), type = "probability",
                  weights = c(1, 2, 3, 0, NA, 1), na_rm = TRUE, details = "overall",
                  group_by = data.frame(site = c("B", "A", "B", "A", "C", NA)))
stopifnot(identical(z$summary$site, c("B", "A", "C")), identical(z$summary$n_input, c(2L, 2L, 1L)),
          identical(z$summary$n_retained, c(1L, 2L, 0L)), z$diagnostics$missing_keys == 1)
same(z$summary$brier, c(.01, .04, NA))
same(unlist(z$details$overall[1, -1]), c(.03, 1))
gap <- z$diagnostics$undefined
stopifnot(identical(gap$reason[gap$table == "summary" & gap$metric == "auc"], c("one_class", "one_class", "empty")))
cat("the contract omission example matched, including its missing key\n")

# Direct base R references on raw rows, one group at a time.
source("tests/testthat/helper-ranking.R")
source("tests/testthat/helper-thresholds.R")
direct <- function(a, p, m, cut) {
  out <- c(auc = NA, ks = NA, brier = NA, recall = NA, precision = NA, ce = NA)
  out[c("recall", "precision", "ce")] <- direct_table(a, p, cut, m, FALSE, FALSE)[1, c("sensitivity", "precision", "ce")]
  out["auc"] <- auc_pairs(a, p, m)
  if (!is.na(out["auc"])) {
    s <- ranking_blocks(a, p, m)
    out["ks"] <- max(abs(s$tp / max(s$tp) - s$fp / max(s$fp)))
  }
  if (sum(m) > 0) out["brier"] <- sum(m * (a - p)^2) / sum(m)
  out
}
set.seed(2102)
counts <- c(groups = 0, values = 0, undefined = 0)
for (trial in 1:200) {
  n <- sample(10:70, 1)
  y <- sample(c(0, 1, NA), n, TRUE, c(6, 4, 1))
  p <- sample(c(0:20 / 20, NA), n, TRUE, c(rep(1, 21), 1))
  w <- sample(c(0, .5, 1, 4, NA), n, TRUE, c(1, 2, 4, 1, .3))
  key <- data.frame(a = sample(c("u", "v", "w", NA), n, TRUE, c(4, 2, 1, .5)), b = sample(c(1.5, 2, NA), n, TRUE, c(4, 2, .3)))
  cut <- sample(0:20 / 20, 1)
  ask <- sample(c("auc", "ks", "brier", "recall", "precision", "ce"))
  z <- modelMetrics(y, p, ask, weights = w, na_rm = TRUE, type = "probability", cutoff = cut, group_by = key,
                    details = "overall")
  id <- ifelse(is.na(key$a) | is.na(key$b), NA, paste(key$a, key$b))
  order <- unique(id[!is.na(id)])
  stopifnot(identical(paste(z$summary$a, z$summary$b), order), z$diagnostics$missing_keys == sum(is.na(id)),
            sum(z$summary$n_input) + sum(is.na(id)) == n)
  keep <- !is.na(y) & !is.na(p) & !is.na(w) & !is.na(id)
  refs <- t(vapply(order, function(g) direct(y[keep & id %in% g], p[keep & id %in% g], w[keep & id %in% g], cut), numeric(6)))
  mass <- vapply(order, function(g) sum(w[keep & id %in% g]), 0)
  kept <- vapply(order, function(g) sum(keep & id %in% g), 0L)
  stopifnot(identical(z$summary$n_retained, unname(kept)))
  same(z$summary$weight_sum, mass)
  same(unlist(z$summary[ask]), as.vector(refs[, ask]))
  overall <- rbind(direct(y[keep], p[keep], w[keep], cut), colMeans(refs),
                   apply(refs, 2, function(v) if (any(mass > 0)) sum((v * mass)[mass > 0]) / sum(mass) else NA))
  same(unlist(z$details$overall[ask]), as.vector(overall[, ask]))
  # Every gap has one reason that follows from the group's own rows.
  gap <- z$diagnostics$undefined
  one <- vapply(order, function(g) length(unique(y[keep & id %in% g & w > 0])) < 2L, NA)
  reason <- ifelse(kept == 0, "empty", ifelse(mass == 0, "zero_weight", ifelse(one, "one_class", "zero_denominator")))
  mine <- gap[gap$table == "summary", ]
  stopifnot(nrow(mine) == sum(is.na(refs)), identical(mine$reason, unname(reason[mine$row])),
            identical(paste(mine$a, mine$b), order[mine$row]), sum(gap$table == "overall") == sum(is.na(overall)))
  counts <- counts + c(length(order), length(refs) + length(overall), nrow(gap))
}
cat("200 grouped requests matched", counts[["values"]], "direct values across", counts[["groups"]], "groups\n")
cat(counts[["undefined"]], "undefined values each had one correct reason\n")
