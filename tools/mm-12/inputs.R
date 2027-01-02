inputs <- function(n, shape) {
  set.seed(9917)
  z <- runif(n)
  y <- as.numeric(runif(n) < .02 + .5 * z^2)
  grid <- round(z * 10000) / 10000
  x <- switch(shape,
    uniform = z, skew = z^4, grid = grid, integer = as.integer(round(1000 * z)),
    sparse = (floor(z * 113) - 50) * 1e6,
    tied = rep(.5, n),
    collision = { grid[n - 1L] <- .5; grid[n] <- .5 + .Machine$double.eps / 2; grid },
    extreme = { z[1:2] <- c(-1e308, 1e308); z },
    cap = { z[1:128] <- rep(c(-1, 2), 64); z },
    ordered = z, reversed = z, stop("Unknown shape"))
  if (shape %in% c("ordered", "reversed")) {
    i <- order(x, decreasing = shape == "reversed")
    x <- x[i]
    y <- y[i]
  }
  list(x = x, y = y)
}
