# Check packages that use ModelMetrics with each build. Runs in the downstream workflow.
#   list                 The direct reverse dependencies on CRAN and Bioconductor today, as JSON
#   uses PACKAGE         The lines of its source that mention ModelMetrics or call its functions
#   deps PACKAGE         Install what its check needs and isn't there yet
#   check PACKAGE NAME LIB   R CMD check with the ModelMetrics in LIB, into artifacts/downstream/NAME.
#                        Applies patches/PACKAGE.patch if NAME ends in -patched
#   compare PACKAGE      What differs between the checks with cran and with candidate. A package
#                        with a patch has to pass with the patch, in both builds
arg <- commandArgs(TRUE)
out <- "artifacts/downstream"
dir.create(out, showWarnings = FALSE, recursive = TRUE)
bioc <- "https://bioconductor.org/packages/release/bioc"
index <- function() {
  one <- function(repo, url) {
    db <- as.data.frame(utils::available.packages(contriburl = paste0(url, "/src/contrib"), filters = "duplicates"), stringsAsFactors = FALSE)
    kinds <- c("Depends", "Imports", "LinkingTo", "Suggests", "Enhances")
    has <- vapply(kinds, function(k) grepl("(^|[[:space:],])ModelMetrics([[:space:],(]|$)", ifelse(is.na(db[[k]]), "", db[[k]])), logical(nrow(db)))
    rows <- which(rowSums(has) > 0)
    data.frame(package = db$Package[rows], version = db$Version[rows], repo = rep(repo, length(rows)),
               relationship = apply(has[rows, , drop = FALSE], 1L, function(h) paste(kinds[h], collapse = ", ")))
  }
  rbind(one("CRAN", "https://cran.r-project.org"), one("Bioconductor", bioc))
}
source_archive <- function(pkg) {
  file <- list.files(out, paste0("^", pkg, "_.*[.]tar[.]gz$"), full.names = TRUE)
  if (!length(file)) file <- utils::download.packages(pkg, out, type = "source", repos = c("https://cran.r-project.org", bioc), quiet = TRUE)[, 2L]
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
unpack <- function(pkg) {
  stage <- tempfile()
  utils::untar(source_archive(pkg), exdir = stage)
  file.path(stage, pkg)
}
patch_of <- function(pkg) file.path("tools/mm-28/patches", paste0(pkg, ".patch"))
# Times and temporary paths differ between any two runs.
clean <- function(x) {
  x <- x[!c(FALSE, grepl("elapsed *$", x[-length(x)]))]
  x <- gsub("\\[[0-9ms:./ ]+\\]|[0-9.]+ ?(s|secs|seconds|mins|ms)\\b|/tmp/[^ '\"]*|Rtmp[A-Za-z0-9]+|0x[0-9a-f]+", "<>", x)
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
    stage <- unpack(arg[2L])
    files <- grep("^inst/doc/", list.files(stage, "[.](R|r|Rmd|Rnw|qmd|Rd)$|NAMESPACE$", recursive = TRUE), value = TRUE, invert = TRUE)
    names <- getNamespaceExports("ModelMetrics")
    imports <- grep("ModelMetrics", readLines(file.path(stage, "NAMESPACE"), warn = FALSE), value = TRUE)
    from <- intersect(names, unlist(strsplit(gsub("importFrom\\(ModelMetrics,|\\)|\"", "", imports), ", *")))
    if (any(grepl("^import\\(", imports))) from <- names
    used <- FALSE
    for (f in files) {
      lines <- readLines(file.path(stage, f), warn = FALSE)
      bare <- if (any(grepl("(library|require)\\(ModelMetrics", lines, useBytes = TRUE))) names else from
      hit <- grep(paste0("ModelMetrics", if (length(bare)) paste0("|(^|[^A-Za-z0-9_.$:])(", paste(bare, collapse = "|"), ") *\\(")), lines, useBytes = TRUE)
      hit <- hit[!grepl("^ *#", lines[hit], useBytes = TRUE)]
      if (length(hit)) cat(sprintf("%s:%d: %s\n", f, hit, substr(trimws(lines[hit]), 1L, 160L)), sep = "")
      used <- used || length(hit) > 0L
    }
    if (!used) cat("No use outside DESCRIPTION\n")
  },
  deps = {
    # Binary packages leave out what they link to, and one failure must not stop the rest.
    fields <- read.dcf(file.path(unpack(arg[2L]), "DESCRIPTION"), c("Depends", "Imports", "LinkingTo", "Suggests"))
    needed <- setdiff(unique(trimws(sub("[(].*", "", unlist(strsplit(fields[!is.na(fields)], ","))))), c("R", ""))
    absent <- function() needed[!nzchar(vapply(needed, function(p) system.file(package = p), ""))]
    library(pak, lib.loc = Sys.getenv("R_LIB_FOR_PAK"))
    for (p in absent()) try(pak::pkg_install(paste0("any::", p), ask = FALSE, upgrade = FALSE))
    cat("Needed:", length(needed), "packages. Not available:", if (length(absent())) absent() else "none", "\n")
  },
  check = {
    dir <- file.path(out, arg[3L])
    dir.create(dir, showWarnings = FALSE)
    lib <- normalizePath(arg[4L])
    archive <- source_archive(arg[2L])
    if (endsWith(arg[3L], "-patched")) {
      source <- unpack(arg[2L])
      stopifnot(system2("patch", c("-p1", "-d", shQuote(source), "-i", shQuote(normalizePath(patch_of(arg[2L]))))) == 0L)
      archive <- file.path(normalizePath(dir), basename(archive))
      here <- setwd(dirname(source))
      utils::tar(archive, arg[2L], compression = "gzip", tar = "internal")
      setwd(here)
    }
    Sys.setenv(R_LIBS = paste(c(lib, .libPaths()), collapse = .Platform$path.sep), `_R_CHECK_FORCE_SUGGESTS_` = "false",
               `_R_CHECK_CRAN_INCOMING_` = "false", NOT_CRAN = "true")
    used <- system2("Rscript", c("--vanilla", "-e", shQuote('cat(find.package("ModelMetrics"), as.character(packageVersion("ModelMetrics")))')), stdout = TRUE)
    stopifnot(startsWith(used, lib))
    cat(arg[2L], "with ModelMetrics", sub(".* ", "", used), "\n")
    system2(file.path(R.home("bin"), "R"), c("CMD", "check", "--no-manual", paste0("--output=", shQuote(normalizePath(dir))), shQuote(archive)),
            stdout = file.path(dir, "check.out"), stderr = file.path(dir, "check.out"))
    print(table(steps(log_of(arg[3L], arg[2L]))$status))
  },
  compare = {
    pkg <- arg[2L]
    bad <- c(OK = 0, INFO = 0, SKIPPED = 0, NOTE = 1, WARNING = 2, ERROR = 3)
    level <- function(x) ifelse(is.na(x) | !x %in% names(bad), 0, bad[x])
    count <- function(d) sprintf("%d errors, %d warnings, %d notes", sum(d$status == "ERROR"), sum(d$status == "WARNING"), sum(d$status == "NOTE"))
    # TRUE if the candidate does no worse than CRAN 1.2.2.2.
    compare <- function(names) {
      both <- lapply(names, function(n) steps(log_of(n, pkg)))
      all <- merge(both[[1L]], both[[2L]], by = "name", all = TRUE, suffixes = c(".cran", ".candidate"))
      worse <- level(all$status.candidate) > level(all$status.cran)
      better <- level(all$status.candidate) < level(all$status.cran)
      cat("\n", pkg, "\n", sprintf("%-18s %s\n", names, vapply(both, count, "")), sprintf("%-18s %d\n", c("worse", "better"), c(sum(worse), sum(better))), sep = "")
      for (i in which(worse | better)) cat("\n--- ", all$name[i], "\n-- cran\n", all$text.cran[i], "\n-- candidate\n", all$text.candidate[i], "\n", sep = "")
      for (i in which(!worse & !better & level(all$status.cran) > 1)) cat("\n--- in both: ", substr(all$text.cran[i], 1L, 1500L), "\n", sep = "")
      # Results printed by the examples and tests can change without a different status.
      printed <- function(n) {
        files <- list.files(file.path(out, n, paste0(pkg, ".Rcheck")), "[.]Rout([.]fail)?$", recursive = TRUE)
        files[!startsWith(files, paste0(pkg, "/"))]
      }
      for (f in union(printed(names[1L]), printed(names[2L]))) {
        path <- file.path(out, names, paste0(pkg, ".Rcheck"), f)
        if (!all(file.exists(path))) { cat("\n", f, " exists for one build only\n", sep = ""); next }
        kept <- lapply(path, function(p) { t <- tempfile(); writeLines(clean(readLines(p, warn = FALSE)), t); t })
        change <- suppressWarnings(system2("diff", c("-U2", kept[[1L]], kept[[2L]]), stdout = TRUE))
        cat("\n", f, ": ", if (length(change)) paste0("output differs\n", paste(utils::head(change[-(1:2)], 60L), collapse = "\n")) else "same output", "\n", sep = "")
      }
      # Two checks that stopped early agree, but show nothing.
      early <- any(both[[2L]]$status == "ERROR" & grepl("package dependencies|can be installed", both[[2L]]$name))
      if (early) cat("\nThe check stopped before it used ModelMetrics\n")
      !any(worse) && !early
    }
    good <- compare(c("cran", "candidate"))
    if (file.exists(patch_of(pkg))) {
      if (good) stop("The patch isn't needed")
      cat("\nWith ", patch_of(pkg), "\n", sep = "")
      good <- compare(c("cran-patched", "candidate-patched")) && !any(steps(log_of("cran-patched", pkg))$status == "ERROR")
    }
    if (!good) quit(status = 1L)
  })
