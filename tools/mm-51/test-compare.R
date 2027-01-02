# Run from the repository root. Exercise the audit independently of the package.
source("tools/mm-51/compare.R")
ref <- list(points = data.frame(x = c(Inf, .5, NA_real_), flag = c(TRUE, NA, FALSE)),
            direction = "higher", reason = NA_character_)
change <- function(x) { z <- ref; z$points$x <- x; z }
stopifnot(same(ref, ref), same(change(c(Inf, .5 + 1e-13, NA_real_)), ref),
          !same(change(c(Inf, .5 + 2e-12, NA_real_)), ref),
          !same(change(c(-Inf, .5, NA_real_)), ref),
          !same(change(c(Inf, .5, NaN)), ref),
          !same(rev(ref), ref), !same(ref[-1], ref),
          !same(as.list(ref$points), ref$points),
          !same(matrix(1:4, 2), 1:4), !same(NA_character_, NA),
          !same(c(TRUE, NA), c(TRUE, FALSE)), !same(TRUE, 1),
          !same("lower", "higher"), same(1:2, c(1, 2)))
cat("MM-51 structured comparison controls passed\n")
