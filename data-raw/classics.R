# Run from the repository root with Mcomp 2.8 and pROC 1.19.0.1.
# Only regeneration needs these packages. The .rda files work offline.
save_example <- function(name, value) {
  stopifnot(is.data.frame(value), !anyNA(value))
  env <- new.env(parent = emptyenv())
  assign(name, value, envir = env)
  save(list = name, envir = env, file = file.path("data", paste0(name, ".rda")),
       version = 2, compress = "xz")
}

# Brier (1950), Table 1. The no-rain column is the complement.
save_example("brier1950", data.frame(
  occasion = 1:10, rain = c(0L, 1L, 1L, 1L, rep(0L, 6)),
  probability = c(.7, .9, .8, .4, .2, 0, 0, 0, 0, .1)
))

# Miller & Nicely (1955), Table XVIII, rows spoken, columns heard.
sounds <- c("p", "t", "k", "b", "d", "g")
counts <- matrix(c(
  117, 58, 115, 14, 10, 2,
  74, 101, 103, 8, 4, 6,
  105, 109, 153, 5, 8, 4,
  13, 9, 10, 217, 45, 26,
  3, 4, 5, 47, 200, 117,
  3, 11, 8, 45, 147, 94
), nrow = 6, byrow = TRUE)
save_example("millerNicely1955", data.frame(
  spoken = factor(rep(sounds, each = 6), levels = sounds),
  heard = factor(rep(sounds, 6), levels = sounds),
  count = as.integer(t(counts))
))

# Box & Cox (1964), Table 1, read across each row within poison.
save_example("boxCox1964", data.frame(
  poison = factor(rep(c("I", "II", "III"), each = 16)),
  treatment = factor(rep(LETTERS[1:4], 12)),
  time = c(31,82,43,45, 45,110,45,71, 46,88,63,66, 43,72,76,62,
           36,92,44,56, 29,61,35,102, 40,49,31,71, 23,124,40,38,
           22,30,23,30, 21,37,25,36, 18,38,24,31, 23,29,22,33) / 100
))

# Hanley & McNeil (1982), Table I. Expansion preserves ties, not patient order.
save_example("hanleyMcNeil1982", data.frame(
  abnormal = rep(0:1, c(58, 51)),
  rating = rep(rep(1:5, 2), c(33, 6, 6, 11, 2, 3, 2, 2, 11, 33))
))

# Altman & Bland (1994), Diagnostic tests 1. TP, FP, FN, TN.
binary_cases <- function(counts) {
  data.frame(actual = rep(c(1L, 0L, 1L, 0L), counts),
             predicted = rep(c(1L, 1L, 0L, 0L), counts))
}
save_example("altmanBland1994", binary_cases(c(231, 32, 27, 54)))

# Makridakis & Hibon (2000), Table 6, horizon 1. Match by series ID.
# An unpacked CRAN source directory also works without installing forecast.
src <- Sys.getenv("MCOMP_SOURCE")
if (nzchar(src)) {
  stopifnot(read.dcf(file.path(src, "DESCRIPTION"))[1, "Version"] == "2.8")
  load(file.path(src, "data", "M3.rda"))
  load(file.path(src, "data", "M3Forecast.rda"))
} else {
  stopifnot(packageVersion("Mcomp") == "2.8")
  data("M3", "M3Forecast", package = "Mcomp")
}
ids <- names(M3)
first <- function(method) {
  f <- M3Forecast[[method]]
  stopifnot(!anyDuplicated(rownames(f)), setequal(ids, rownames(f)))
  f[ids, 1]
}
save_example("m3First2000", data.frame(
  series = ids, actual = unname(vapply(M3, function(s) s$xx[1], numeric(1))),
  naive2 = first("NAIVE2"), theta = first("THETA"), stringsAsFactors = FALSE
))

# Fawcett (2006), Figure 3, in descending score order.
save_example("fawcett2006", data.frame(
  instance = 1:20,
  actual = as.integer(1:20 %in% c(1, 2, 4, 5, 6, 9, 11, 13, 17, 19)),
  score = c(.9, .8, .7, .6, .55, .54, .53, .52, .51, .505,
            .4, .39, .38, .37, .36, .35, .34, .33, .30, .1)
))

# Robin et al. (2011), public aSAH subset. Keep marginal counts only.
stopifnot(packageVersion("pROC") == "1.19.0.1")
data("aSAH", package = "pROC")
by_score <- function(marker) {
  x <- aSAH[[marker]]
  if (is.factor(x)) x <- as.numeric(as.character(x))
  stopifnot(!anyNA(x))
  values <- sort(unique(x))
  index <- match(x, values)
  data.frame(marker = marker, score = values,
             good = tabulate(index[aSAH$outcome == "Good"], length(values)),
             poor = tabulate(index[aSAH$outcome == "Poor"], length(values)),
             stringsAsFactors = FALSE)
}
save_example("robin2011", rbind(by_score("wfns"), by_score("s100b")))

# Chicco & Jurman (2020), Table 4. Reorder the columns to TP, FP, FN, TN.
cases <- list(A1 = c(90, 9, 1, 0), A2 = c(5, 6, 70, 19),
              B1 = c(47, 45, 3, 5), B2 = c(10, 4, 40, 46),
              C1 = c(9, 89, 1, 1), C2 = c(2, 1, 9, 88))
save_example("chiccoJurman2020", do.call(rbind, lapply(names(cases), function(id) {
  data.frame(scenario = id, binary_cases(cases[[id]]), stringsAsFactors = FALSE)
})))
