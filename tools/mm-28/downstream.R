# Check packages that use ModelMetrics with each build. Runs in the downstream workflow.
#   list                 The direct reverse dependencies on CRAN and Bioconductor today, as JSON
#   uses PACKAGE         The lines of its source that mention ModelMetrics or call its functions
#   check PACKAGE NAME LIB   R CMD check with the ModelMetrics in LIB, into artifacts/downstream/NAME
#   compare PACKAGE      What differs between the checks with cran and with candidate
arg <- commandArgs(TRUE)
out <- "artifacts/downstream"
dir.create(out, showWarnings = FALSE, recursive = TRUE)
bioc <- function() sprintf("https://bioconductor.org/packages/%s/bioc", tools:::.BioC_version_associated_with_R_version())
index <- function() {
  one <- function(repo, url) {
    db <- as.data.frame(utils::available.packages(contriburl = paste0(url, "/src/contrib"), filters = "duplicates"), stringsAsFactors = FALSE)
    kinds <- c("Depends", "Imports", "LinkingTo", "Suggests", "Enhances")
    has <- vapply(kinds, function(k) grepl("(^|[[:space:],])ModelMetrics([[:space:],(]|$)", ifelse(is.na(db[[k]]), "", db[[k]])), logical(nrow(db)))
    rows <- which(rowSums(has) > 0)
    data.frame(package = db$Package[rows], version = db$Version[rows], repo = rep(repo, length(rows)),
               relationship = apply(has[rows, , drop = FALSE], 1L, function(h) paste(kinds[h], collapse = ", ")))
  }
  rbind(one("CRAN", "https://cran.r-project.org"), one("Bioconductor", bioc()))
}
source_archive <- function(pkg) {
  file <- list.files(out, paste0("^", pkg, "_.*[.]tar[.]gz$"), full.names = TRUE)
  if (!length(file)) file <- utils::download.packages(pkg, out, type = "source", repos = c("https://cran.r-project.org", bioc()), quiet = TRUE)[, 2L]
  stopifnot(length(file) == 1L)
  normalizePath(file)
}
log_of <- function(name, pkg) file.path(out, name, paste0(pkg, ".Rcheck"), "00check.log")
# One row for each step of a check: its name and everything printed for it.
steps <- function(file) {
  lines <- readLines(file, encoding = "UTF-8", warn = FALSE)
  start <- grep("^\\* ", lines)
  text <- mapply(function(from, to) paste(lines[from:to], collapse = "\n"), start, c(start[-1L] - 1L, length(lines)))
  name <- sub(" [.][.][.].*$", "", sub("^\\* ", "", lines[start]))
  status <- regmatches(text, regexpr("(OK|NOTE|WARNING|ERROR|SKIPPED|INFO)(?=\n|$| )", text, perl = TRUE), invert = NA)
  found <- vapply(status, function(s) if (length(s) > 1L) s[2L] else "", "")
  data.frame(name, status = found, text)[grepl("^checking", name), ]
}
# Times and temporary paths differ between any two runs.
clean <- function(x) {
  x <- gsub("\\[[0-9ms./ ]+\\]|[0-9.]+ ?(s|secs|seconds|mins|ms)\\b|/tmp/[^ '\"]*|Rtmp[A-Za-z0-9]+|0x[0-9a-f]+", "<>", x)
  grep("^(Date|Time|.*elapsed|.*user +system|  *<> *$)|proc[.]time|ModelMetrics.(cran|github|candidate)", x, value = TRUE, invert = TRUE)
}
switch(arg[1L],
  list = {
    found <- index()
    write.table(found, file.path(out, "packages.tsv"), sep = "\t", quote = FALSE, row.names = FALSE)
    message(paste(utils::capture.output(print(found, row.names = FALSE)), collapse = "\n"))
    cat("packages=[", paste0('"', found$package, '"', collapse = ","), "]\n", sep = "")
  },
  uses = {
    stage <- tempfile()
    utils::untar(source_archive(arg[2L]), exdir = stage)
    files <- list.files(stage, "[.](R|r|Rmd|Rnw|qmd|Rd)$|NAMESPACE$", recursive = TRUE)
    names <- getNamespaceExports("ModelMetrics")
    imports <- grep("ModelMetrics", readLines(file.path(stage, arg[2L], "NAMESPACE"), warn = FALSE), value = TRUE)
    from <- intersect(names, unlist(strsplit(gsub("importFrom\\(ModelMetrics,|\\)|\"", "", imports), ", *")))
    if (any(grepl("^import\\(", imports))) from <- names
    call <- paste0("ModelMetrics", if (length(from)) paste0("|(^|[^A-Za-z0-9_.$:])(", paste(from, collapse = "|"), ") *\\("))
    for (f in files) {
      lines <- readLines(file.path(stage, f), warn = FALSE)
      hit <- grep(call, lines, useBytes = TRUE)
      hit <- hit[!grepl("^ *#", lines[hit], useBytes = TRUE)]
      if (length(hit)) cat(sprintf("%s:%d: %s\n", f, hit, substr(trimws(lines[hit]), 1L, 160L)), sep = "")
    }
  },
  check = {
    dir <- file.path(out, arg[3L])
    dir.create(dir, showWarnings = FALSE)
    lib <- normalizePath(arg[4L])
    Sys.setenv(R_LIBS = paste(c(lib, .libPaths()), collapse = .Platform$path.sep), `_R_CHECK_FORCE_SUGGESTS_` = "false",
               `_R_CHECK_CRAN_INCOMING_` = "false", NOT_CRAN = "true")
    used <- system2("Rscript", c("--vanilla", "-e", shQuote('cat(find.package("ModelMetrics"), as.character(packageVersion("ModelMetrics")))')), stdout = TRUE)
    stopifnot(startsWith(used, lib))
    cat(arg[2L], "with ModelMetrics", sub(".* ", "", used), "\n")
    system2(file.path(R.home("bin"), "R"), c("CMD", "check", "--no-manual", paste0("--output=", shQuote(normalizePath(dir))), shQuote(source_archive(arg[2L]))),
            stdout = file.path(dir, "check.out"), stderr = file.path(dir, "check.out"))
    print(table(steps(log_of(arg[3L], arg[2L]))$status))
  },
  compare = {
    pkg <- arg[2L]
    bad <- c(OK = 0, INFO = 0, SKIPPED = 0, NOTE = 1, WARNING = 2, ERROR = 3)
    both <- lapply(c(cran = "cran", candidate = "candidate"), function(n) steps(log_of(n, pkg)))
    all <- merge(both$cran, both$candidate, by = "name", all = TRUE, suffixes = c(".cran", ".candidate"))
    level <- function(x) ifelse(is.na(x) | !x %in% names(bad), 0, bad[x])
    worse <- level(all$status.candidate) > level(all$status.cran)
    better <- level(all$status.candidate) < level(all$status.cran)
    count <- function(d) sprintf("%d errors, %d warnings, %d notes", sum(d$status == "ERROR"), sum(d$status == "WARNING"), sum(d$status == "NOTE"))
    cat(pkg, "\ncran:      ", count(both$cran), "\ncandidate: ", count(both$candidate), "\nworse:  ", sum(worse), "\nbetter: ", sum(better), "\n")
    for (i in which(worse | better)) cat("\n--- ", all$name[i], "\n-- cran\n", all$text.cran[i], "\n-- candidate\n", all$text.candidate[i], "\n", sep = "")
    for (i in which(!worse & !better & level(all$status.cran) > 1)) cat("\n--- in both: ", substr(all$text.cran[i], 1L, 1500L), "\n", sep = "")
    # Results printed by the examples and tests can change without a different status.
    printed <- function(n) {
      dir <- file.path(out, n, paste0(pkg, ".Rcheck"))
      files <- list.files(dir, "[.]Rout([.]fail)?$", recursive = TRUE)
      files[!startsWith(files, paste0(pkg, "/"))]
    }
    for (f in union(printed("cran"), printed("candidate"))) {
      path <- file.path(out, c("cran", "candidate"), paste0(pkg, ".Rcheck"), f)
      if (!all(file.exists(path))) { cat("\n", f, " exists for one build only\n", sep = ""); next }
      kept <- lapply(path, function(p) { t <- tempfile(); writeLines(clean(readLines(p, warn = FALSE)), t); t })
      change <- suppressWarnings(system2("diff", c("-U2", kept[[1L]], kept[[2L]]), stdout = TRUE))
      cat("\n", f, ": ", if (length(change)) paste0("output differs\n", paste(utils::head(change[-(1:2)], 120L), collapse = "\n")) else "same output", "\n", sep = "")
    }
    if (any(worse)) quit(status = 1L)
  })
