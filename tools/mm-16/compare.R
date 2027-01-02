# Diagnostic comparison only. Production mauc() runs serially.
compare_workers <- function() {
  lib <- normalizePath("artifacts/library", mustWork = TRUE)
  library(ModelMetrics, lib.loc = lib, warn.conflicts = FALSE)
  stopifnot(normalizePath(find.package("ModelMetrics")) == file.path(lib, "ModelMetrics"))
  pool <- parallel::makePSOCKcluster(2L, rscript_args = "--vanilla")
  on.exit(parallel::stopCluster(pool))
  ids <- parallel::clusterCall(pool, function(path) {
    library(ModelMetrics, lib.loc = path, warn.conflicts = FALSE)
    stopifnot(normalizePath(find.package("ModelMetrics")) == file.path(path, "ModelMetrics"))
    Sys.getpid()
  }, lib)
  stopifnot(length(unique(unlist(ids))) == 2L)
  set.seed(1616)
  n <- 100003L
  labels <- paste0("group", 1:8)
  y <- factor(sample(labels, n, replace = TRUE, prob = 1:8), levels = labels)
  scores <- matrix(runif(n * 8), n, dimnames = list(NULL, rev(labels)))
  scores[, 1:4] <- round(scores[, 1:4], 2)
  scores[, 5] <- 1
  scores[, 6] <- seq_len(n)
  for (weight in list(NULL, rep(c(0, .25, 1, 3, .1), length.out = n))) {
    jobs <- lapply(labels, function(name)
      list(member = y == name, score = scores[, name], weight = weight))
    names(jobs) <- labels
    serial <- mauc(y, scores, weights = weight)
    individual <- vapply(jobs, score_class, 0)
    separate <- unlist(parallel::parLapply(pool, jobs, score_class))
    stopifnot(identical(serial$auc, individual), identical(individual, separate),
              identical(serial$mauc, mean(separate)))
    mass <- vapply(jobs, function(job) {
      if (is.null(weight)) sum(job$member) else sum(weight[job$member])
    }, 0)
    by_share <- mauc(y, scores, weights = weight, average = "prevalence")
    stopifnot(identical(by_share$auc, separate),
              isTRUE(all.equal(by_share$mauc, sum(separate * mass) / sum(mass), tolerance = 1e-12)))
    cat(if (is.null(weight)) "Unweighted" else "Weighted", n,
        "rows, 8 classes, serial and two PSOCK workers matched exactly by class\n")
    cat(sprintf("Macro %.12f, prevalence %.12f\n", serial$mauc, by_share$mauc))
  }
}

score_class <- function(job) ModelMetrics::auc(job$member, job$score, weights = job$weight)
compare_workers()
