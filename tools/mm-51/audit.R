# ARGS: private installation library, evidence output directory, optional --check-cases.
args <- commandArgs(TRUE)
lib <- normalizePath(args[1], mustWork = TRUE)
out <- normalizePath(args[2], mustWork = TRUE)
scripts <- dirname(sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)))
.libPaths(c(lib, .libPaths()))
library(ModelMetrics, lib.loc = lib, warn.conflicts = FALSE)
ns <- asNamespace("ModelMetrics")
pkg <- normalizePath(file.path(lib, "ModelMetrics"))
stopifnot(identical(normalizePath(getNamespaceInfo(ns, "path")), pkg),
          startsWith(normalizePath(getLoadedDLLs()[["ModelMetrics"]][["path"]]), paste0(pkg, "/libs/")))
source(file.path(scripts, "cases.R"))
options(digits = 15, width = 100)
clean <- function(x) gsub("[\t\r\n]+", " ", x)
save_table <- function(x, name) {
  write.table(x, file.path(out, name), sep = "\t", quote = FALSE, row.names = FALSE, na = "NA")
}
help <- tools::Rd_db("ModelMetrics", lib.loc = lib)
aliases <- lapply(help, function(topic) {
  tags <- Filter(function(z) identical(attr(z, "Rd_tag"), "\\alias"), topic)
  vapply(tags, function(z) paste(z, collapse = ""), "")
})
topics <- function(sym) {
  keys <- names(aliases)[vapply(aliases, function(a) sym %in% a, logical(1))]
  if (length(keys)) paste(keys, collapse = ",") else "UNMAPPED"
}
render <- function(x) clean(paste(deparse(x, width.cutoff = 200), collapse = " "))
same <- function(a, b) {
  if (is.list(b)) {
    return(is.list(a) && identical(names(a), names(b)) && length(a) == length(b) &&
             all(mapply(same, a, b)))
  }
  is.numeric(a) && identical(dim(a), dim(b)) && length(a) == length(b) &&
    isTRUE(all.equal(as.numeric(a), as.numeric(b), tolerance = 1e-12, scale = 1))
}
probe <- function(kind, sym, fn, example) {
  id <- paste(kind, sym, sep = "-")
  notes <- character()
  if (is.null(example) || is.null(fn)) {
    state <- "unmapped"
    actual <- expected <- "pending"
  } else {
    observed <- tryCatch(withCallingHandlers(do.call(fn, example$args),
      warning = function(w) {
        notes <<- c(notes, conditionMessage(w))
        invokeRestart("muffleWarning")
      }), error = identity)
    failed <- inherits(observed, "error")
    actual <- if (failed) paste("ERROR", conditionMessage(observed)) else render(observed)
    if (!is.null(example$rejection)) {
      expected <- paste("error matching", example$rejection)
      ok <- failed && grepl(example$rejection, conditionMessage(observed), ignore.case = TRUE)
      state <- if (ok) "rejected" else "rejection missing or wrong"
    } else {
      expected <- render(example$expected)
      state <- if (failed) "error" else if (same(observed, example$expected)) "match" else "difference"
    }
    if (length(notes) && state == "match") state <- "review warning"
  }
  data.frame(id = id, interface = sym, topic = topics(if (kind == "edge") sub("[.].*", "", sym) else sym),
             input = if (is.null(example)) "pending" else example$input,
             expected = expected, observed = clean(actual), status = state,
             warnings = clean(paste(notes, collapse = " | ")), reviewer = "pending",
             stringsAsFactors = FALSE)
}

exports <- sort(getNamespaceExports(ns))
reg <- getNamespaceInfo(ns, "S3methods")
reg <- reg[order(reg[, 3]), , drop = FALSE]
api <- lapply(exports, function(name) {
  probe("export", name, getExportedValue(ns, name), vector_case(name))
})
for (i in seq_len(nrow(reg))) {
  metric <- reg[i, 1]
  cls <- reg[i, 2]
  method <- reg[i, 3]
  example <- if (cls == "default") vector_case(metric) else model_case(metric, cls)
  # Exercise dispatch through the exported generic for fitted objects.
  fn <- if (cls == "default") get(method, ns, inherits = FALSE) else getExportedValue(ns, metric)
  api[[length(api) + 1L]] <- probe("method", method, fn, example)
}
api <- do.call(rbind, api)
extra <- do.call(rbind, lapply(names(edges), function(name) {
  metric <- sub("[.].*", "", name)
  fn <- if (metric %in% exports) getExportedValue(ns, metric) else NULL
  probe("edge", name, fn, edges[[name]])
}))
stopifnot(!anyDuplicated(api$id))
save_table(api, "interfaces.tsv")
save_table(extra, "boundaries.tsv")
baseline <- jsonlite::read_json("tools/mm-01/evidence/github-1.2.3/api.json")
previous <- c(baseline$exports, baseline$s3)
old <- vapply(previous, function(entry) entry$formals, "")
current <- vapply(api$interface, function(name) {
  fn <- get(name, envir = ns, inherits = FALSE)
  trimws(paste(head(deparse(args(fn)), -1L), collapse = " "))
}, "")
symbols <- union(names(old), names(current))
signatures <- data.frame(interface = symbols, baseline = unname(old[symbols]),
                         observed = unname(current[symbols]), stringsAsFactors = FALSE)
changed <- is.na(signatures$baseline) | is.na(signatures$observed) |
  signatures$baseline != signatures$observed
save_table(signatures, "signatures.tsv")
# Keep the evidence portable. Do not include library paths or host identifiers.
deps <- sort(unique(c("ModelMetrics", "testthat", "Rcpp", "gbm", "lme4",
                      "randomForest", "rpart", loadedNamespaces())))
inventory <- do.call(rbind, lapply(deps, function(p) {
  desc <- packageDescription(p)
  data.frame(package = p, version = desc$Version, license = clean(desc$License))
}))
save_table(inventory, "dependencies.tsv")
results <- rbind(api, extra)
bad <- !results$status %in% c("match", "rejected") | results$topic == "UNMAPPED"
summary <- c(R.version.string, R.version$platform, sessionInfo()$running,
             paste(length(exports), "exports and", nrow(reg), "registered methods"),
             paste(sum(changed), "added, removed or changed signatures against MM-01 development"),
             paste(nrow(extra), "additional contract cases"),
             paste(sum(results$topic == "UNMAPPED"), "missing help aliases"),
             capture.output(print(table(results$status))),
             paste(sum(bad), "cases require review. Independent sign-off pending."))
writeLines(trimws(summary, which = "right"), file.path(out, "summary.txt"))
cat(summary, sep = "\n")
if (any(bad) || any(changed)) {
  writeLines(c(results$id[bad], signatures$interface[changed]), file.path(out, "HOLD"))
}
# Interface changes still require release review, even when all cases pass.
if ("--check-cases" %in% args && any(bad))
  stop("MM-51 cases require review: ", paste(results$id[bad], collapse = ", "))
