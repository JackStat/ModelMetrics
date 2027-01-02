# Loaded by the instrumented kit driver before run_all(). Preserve its
# generator and reference. Keep individual observations even on disagreement.
file_for <- function(name) file.path("../evidence", paste0(build, "-", name))
record <- function(table, ...) {
  path <- file_for(paste0(table, ".tsv"))
  exists <- file.exists(path)
  write.table(data.frame(...), path, sep = "\t", quote = FALSE,
              col.names = !exists, row.names = FALSE, append = exists)
}
fingerprint <- function(y, x) digest::digest(list(y, x), algo = "sha256", serializeVersion = 2)
versions <- capture.output({
  print(sessionInfo())
  print(RNGkind())
  cat("digest", as.character(packageVersion("digest")), "\n")
  print(data.table::getDTthreads(verbose = TRUE))
  cat("Numeric rounding", data.table::getNumericRounding(), "\n")
  cat("Prototype C++17 flags", system("R CMD config CXX17FLAGS", intern = TRUE), "\n")
  cat("Package C++ flags", system("R CMD config CXXFLAGS", intern = TRUE), "\n")
  print(Sys.getenv(c("OMP_NUM_THREADS", "OMP_THREAD_LIMIT", "R_DATATABLE_NUM_THREADS")))
})
writeLines(trimws(versions, which = "right"), file_for("versions.txt"))

# GitHub #29. Reuse the exact same 100,000 inputs across calls.
repeat_stock <- function() {
  on.exit(data.table::setDTthreads(threads))
  set.seed(52)
  y <- as.numeric(runif(100000) > .5)
  x <- as.numeric(runif(100000))
  ref <- rank_check(y, x)
  key <- fingerprint(y, x)
  for (mode in c("default", "one")) {
    nt <- select_threads(mode, threads)
    values <- replicate(100L, ModelMetrics::auc(y, x))
    record("repeat", mode = mode, threads = nt, trial = seq_along(values),
           reference = number(ref), auc = number(values), sha256 = key)
    stopifnot(identical(key, fingerprint(y, x)))
  }
}
repeat_stock()

run_one <- function(n, name, y, x, nt) {
  mode <- nt
  effective <- select_threads(mode, threads)
  key <- fingerprint(y, x)
  path <- input_file(n, name)
  if (!file.exists(path)) saveRDS(list(y = y, x = x), path, compress = FALSE)
  funcs <- list(package = ModelMetrics::auc, prototype = auc_fast)
  ref <- rank_check(y, x)
  record("inputs", mode = mode, threads = effective, n = n, workload = name,
         events = sum(y), reference = number(ref), sha256 = key)
  batches <- max(1L, as.integer(ceiling(300000 / n)))
  # The untimed warmup is trial 0. Timing excludes record writing and checks.
  for (r in 0:reps) {
    for (k in if (r == 0L || r %% 2L == 1L) 1:2 else 2:1) {
      f <- funcs[[k]]
      invisible(gc(FALSE))
      z <- numeric(if (r == 0L) 1L else batches)
      t0 <- as.numeric(Sys.time())
      for (j in seq_along(z)) z[j] <- f(y, x)
      ms <- (as.numeric(Sys.time()) - t0) * 1000 / length(z)
      record("trials", mode = mode, n = n, workload = name, trial = r,
             method = names(funcs)[k], ms_per_call = if (r == 0L) NA else number(ms),
             aucs = paste(number(z), collapse = ","))
    }
  }
  stopifnot(identical(key, fingerprint(y, x)))
  data.frame(mode = mode, n = n, workload = name, reference = ref)
}
