# One warmed implementation per R process. The parent records peak RSS.
source("setup.R")
args <- commandArgs(TRUE)
nt <- select_threads(args[1], data.table::getDTthreads())
d <- readRDS(input_file(args[2], args[3]))
# Both processes load the same cached prototype. Do not compile in a measured worker.
Rcpp::sourceCpp("candidate.cpp")
f <- switch(args[4], package = ModelMetrics::auc, prototype = auc_fast, stop("Unknown method"))
warm <- c(f(d$y, d$x), f(d$y, d$x))
invisible(gc())
profile <- tempfile()
Rprofmem(profile)
z <- f(d$y, d$x)
Rprofmem(NULL)
bytes <- grep("^[0-9]+ ", readLines(profile), value = TRUE)
allocated <- sum(as.numeric(sub(" .*", "", bytes)))
stopifnot(is.finite(allocated))
cat(nt, paste(number(c(warm, z)), collapse = ","), number(allocated),
    file = "../profile.tsv", sep = "\t")
