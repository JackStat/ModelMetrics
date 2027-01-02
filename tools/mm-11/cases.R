# Deterministic input recipes. Each case can be regenerated on its own.
ranking_sizes <- c(2L, 17L, 512L, 3999L, 4000L, 13000L, 101003L, 300001L)
ranking_modes <- c("continuous", "integer", "grid", "skew", "outlier",
                   "mostly_tied", "rare", "constant", "adjacent", "extremes",
                   "signed_zero", "subnormal", "seven_levels", "ordered", "sparse")

ranking_case <- function(n, mode) {
  stopifnot(n %in% ranking_sizes, mode %in% ranking_modes)
  set.seed(91542L + 100L * match(n, ranking_sizes) + match(mode, ranking_modes))
  y <- as.integer(runif(n) < if (mode == "rare") .1 else .5)
  y[c(1L, n)] <- 0:1
  u <- runif(n)
  x <- switch(mode,
    continuous = u,
    integer = as.integer(u * 1001),
    grid = round(u, 4),
    skew = u^14,
    outlier = replace(u, 1L, -1e8),
    mostly_tied = ifelse(u < .02, u, .3456789),
    rare = u - .5,
    constant = rep(-234, n),
    adjacent = ifelse(u < .5, .5, .5 + .Machine$double.eps / 2),
    extremes = replace(u, 1:2, c(-1, 1) * .Machine$double.xmax),
    signed_zero = ifelse(u < .3, -0, ifelse(u < .8, 0, 1)),
    subnormal = u * 1e-315,
    seven_levels = floor(u * 7) / 6,
    ordered = (seq_len(n) - 1) / n,
    sparse = floor(u * 1e5))
  list(y = y, x = x)
}

# Five entries, least significant bit and trit first, as in the team prototype.
ranking_five <- function(mask, code) {
  stopifnot(mask %in% 1:30, code %in% 0:242)
  list(y = as.integer(intToBits(mask))[1:5],
       x = as.integer((code %/% (3^(0:4))) %% 3))
}
