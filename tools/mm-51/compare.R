# Keep structured results intact. Compare numeric entries individually so
# a single wrong point cannot disappear into a table-wide average.
same <- function(a, b) {
  if (!identical(dim(a), dim(b)) || length(a) != length(b)) return(FALSE)
  if (is.list(b)) {
    if (!is.list(a) || !identical(is.data.frame(a), is.data.frame(b)) ||
        !identical(names(a), names(b))) return(FALSE)
    return(all(vapply(seq_along(b), function(i) same(a[[i]], b[[i]]), logical(1))))
  }
  # A correct value under the wrong class or cell label is a wrong result.
  if (!identical(names(a), names(b)) || !identical(dimnames(a), dimnames(b))) return(FALSE)
  if (is.character(b) || is.logical(b)) return(identical(a, b))
  if (!is.numeric(a) || !is.numeric(b)) return(FALSE)
  x <- as.numeric(a)
  y <- as.numeric(b)
  finite <- is.finite(y)
  identical(is.finite(x), finite) && identical(x[!finite], y[!finite]) &&
    all(abs(x[finite] - y[finite]) <= 1e-12)
}
