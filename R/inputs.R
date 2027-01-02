.plain_numeric <- function(x) {
  !is.object(x) && is.null(dim(x)) && typeof(x) %in% c("integer", "double")
}

# The plain values of an outcome, prediction or weight. predict() returns a matrix with
# one column for some models and a time series for others, and both still hold one number
# per row. Rows match by position, so a matrix counts column by column. Dates, times and
# integer64 keep their class and fail the checks, because their stored number isn't the value.
.values <- function(x) {
  if (!is.object(x) && is.null(dim(x))) return(x)
  if (!is.atomic(x) || is.factor(x) || inherits(x, c("Date", "POSIXct", "difftime", "integer64")))
    return(x)
  as.vector(unclass(x))
}

# Whether modelMetrics() has one score for each row instead of a column for each class.
.one_score <- function(x) {
  size <- dim(x)
  is.null(size) || (!is.data.frame(x) && (length(size) == 1L || (length(size) == 2L && size[2L] == 1L)))
}

.flag <- function(x) {
  is.logical(x) && !is.object(x) && is.null(dim(x)) && length(x) == 1L && !is.na(x)
}

.label_vector <- function(x) {
  is.null(dim(x)) && (is.factor(x) || (!is.object(x) &&
    typeof(x) %in% c("character", "logical", "integer", "double")))
}

# The keys of an ungrouped call: one row without columns. Building it takes a
# quarter of a small call, so it is made once.
.no_keys <- data.frame(row.names = 1L)

# Keep first-seen complete keys, including groups that lose all predictions.
.group_keys <- function(group, n, na_rm) {
  if (is.null(group)) return(list(id = NULL, keys = .no_keys))
  if (!is.data.frame(group) || ncol(group) == 0L || nrow(group) != n ||
      anyDuplicated(names(group)) || anyNA(names(group)) || any(!nzchar(names(group))))
    stop("group_by must be an aligned data frame with unique named columns")
  id <- NULL
  for (j in seq_along(group)) {
    x <- group[[j]]
    if (!is.atomic(x) || !is.null(dim(x)) || length(x) != n || is.complex(x))
      stop("group_by must contain aligned atomic vectors")
    # Match stored codes and numbers, never the printed labels.
    if (is.factor(x)) x <- as.integer(x)
    else if (inherits(x, c("Date", "POSIXct", "difftime"))) x <- unclass(x)
    code <- if (is.integer(x) && !is.object(x)) number_keys_(x)
    if (is.null(code)) {
      values <- unique(x)
      if (any(is.infinite(values))) stop("Nonfinite group key ", names(group)[j])
      code <- match(x, values[!is.na(values)])
    }
    if (!na_rm && anyNA(code))
      stop("Missing ", names(group)[j], " at row ", which(is.na(code))[1L])
    id <- if (is.null(id)) code else .pair_codes(id, code)
  }
  list(id = id, keys = group[first_rows_(id), , drop = FALSE])
}

# Number the pairs of two codes in order of first use. A missing part leaves
# the pair missing. Doubles hold every product up to 2^53 exactly.
.pair_codes <- function(a, b) {
  size <- max(b, 1L, na.rm = TRUE)
  top <- max(a, 1L, na.rm = TRUE) * as.numeric(size)
  pair <- if (top < .Machine$integer.max) (a - 1L) * size + b else
    if (top <= 2^53) (a - 1) * size + b else ifelse(is.na(a) | is.na(b), NA, paste(a, b))
  values <- unique(pair)
  match(pair, values[!is.na(values)])
}

# Put the retained rows of each group next to each other, in their original
# order. `ends` holds the last row of each group, so native code can score a
# group in place. Inputs without groups or dropped rows are already in order.
# `rows` has the original row numbers if `index` asks for them, or NULL if
# nothing moved.
.arrange <- function(d, columns = c("actual", "predicted", "weights"), index = FALSE) {
  if (!is.null(d$weights)) d$weights <- as.numeric(d$weights)
  if (is.null(d$id) && is.null(d$keep)) {
    d$ends <- length(d$actual)
    return(d)
  }
  z <- arrange_rows_(d[columns], d$id, nrow(d$keys), d$keep, length(d$actual), index)
  d[columns] <- z$columns
  d$ends <- z$ends
  d$rows <- z$rows
  d
}

# data.frame() checks and converts each column, which costs more than the
# calculation on small inputs. Use this for aligned plain columns.
.frame <- function(columns) {
  structure(columns, row.names = .set_row_names(length(columns[[1L]])), class = "data.frame")
}

# Set operations on distinct names. Those of base R take a quarter of a small
# report, because they first look for methods.
.shared <- function(x, y) x[x %in% y]
.without <- function(x, y) x[!x %in% y]
.same_set <- function(x, y) all(x %in% y) && all(y %in% x)

# CRAN allows a package two cores while it is checked.
.check_threads <- function(threads) {
  if (!.plain_numeric(threads) || length(threads) != 1L || !is.finite(threads) ||
      threads < 1 || threads != floor(threads))
    stop("threads must be a whole number of at least 1")
  limited <- !tolower(Sys.getenv("_R_CHECK_LIMIT_CORES_")) %in% c("", "false")
  as.integer(min(threads, if (limited) 2L else 1024L))
}

.metric_inputs <- function(actual, predicted, kind, weights = NULL, group = NULL,
                           event = NULL, na_rm = FALSE, cutoff = NA_real_,
                           inclusive = FALSE, lower = FALSE, mask = FALSE) {
  if (!.flag(na_rm)) stop("na_rm must be a single logical value")
  actual <- .values(actual)
  predicted <- .values(predicted)
  weights <- .values(weights)
  n <- length(actual)
  if (n > .Machine$integer.max) stop("Unsupported input length")
  if (length(predicted) != n || (!is.null(weights) && length(weights) != n))
    stop("Expected aligned vectors of the same length for actual, predicted and weights")
  if (!is.null(weights) && !.plain_numeric(weights)) stop("weights must be a numeric vector")
  if (kind == "labels") {
    text <- function(z) is.factor(z) || is.character(z)
    if (!.label_vector(actual) || !.label_vector(predicted) || text(actual) != text(predicted))
      stop("Expected comparable vectors of numeric or character labels")
    if (text(actual)) {
      a <- as.character(actual)
      b <- as.character(predicted)
      levels <- unique(c(a[!is.na(a)], b[!is.na(b)]))
      actual <- match(a, levels)
      predicted <- match(b, levels)
    }
  } else {
    # TRUE and FALSE count as 1 and 0, as in arithmetic.
    number <- function(z) .plain_numeric(z) || (.label_vector(z) && is.logical(z))
    if (!number(predicted)) stop("predicted must be a numeric vector")
    if (kind %in% c("score", "probability")) actual <- .binary_truth(actual, event)
    else if (!number(actual)) stop("actual must be a numeric vector")
  }
  groups <- .group_keys(group, n, na_rm)
  scan <- input_rows_(actual, predicted, weights, groups$id, nrow(groups$keys), kind, na_rm,
                      cutoff, inclusive, lower, mask)
  c(list(actual = actual, predicted = predicted, weights = weights), groups, scan)
}

# Compact only for existing scalar kernels. Reports retain original row indices.
.scalar_inputs <- function(actual, predicted, kind, event = NULL,
                           weights = NULL, na_rm = FALSE) {
  if (!is.null(event) && !kind %in% c("score", "probability"))
    stop("event only applies to binary scores or probabilities")
  .compact_rows(.metric_inputs(actual, predicted, kind, weights, event = event, na_rm = na_rm))
}

.compact_rows <- function(d) {
  w <- d$weights
  if (d$n_retained != length(d$actual) || (!is.null(w) && any(w == 0, na.rm = TRUE))) {
    take <- if (is.null(w)) d$keep else if (is.null(d$keep)) w > 0 else d$keep & w > 0
    d$actual <- d$actual[take]
    d$predicted <- d$predicted[take]
    if (!is.null(w)) d$weights <- w[take]
  }
  d
}

.undefined_input <- function(d, ranking = FALSE) {
  reason <- if (!d$n_retained) "empty inputs" else if (!d$weight_sum) "zero_weight" else
    if (ranking && (!d$positive || !d$negative)) "one_class"
  if (is.null(reason)) return(FALSE)
  warning("Metric undefined for ", reason, call. = FALSE)
  TRUE
}

.check_dots <- function(...) {
  if (length(substitute(list(...))) > 1L) stop("unused metric argument")
}

# Build the class map before omission. A missing row must never renumber a
# class or allow an unknown label to reach the scoring code.
.class_map <- function(actual, columns, size, classes) {
  if (is.null(classes)) {
    if (is.null(columns)) stop("Supply class column names or an explicit classes order")
    classes <- if (is.factor(actual)) levels(actual) else as.character(sort(unique(actual)))
  } else {
    if (!.label_vector(classes) || anyNA(classes) || any(is.infinite(classes)))
      stop("Invalid classes")
    if (is.null(columns)) columns <- as.character(classes)
  }
  labels <- as.character(classes)
  if (length(columns) != size || anyNA(columns) || any(!nzchar(columns)) ||
      anyDuplicated(columns) || anyDuplicated(labels))
    stop("Supply one unique, nonempty class name per prediction column")
  if (!.same_set(columns, labels) || (is.factor(actual) && !.same_set(levels(actual), labels)))
    stop("Prediction columns must match the full class vocabulary, including unused levels")

  if (.plain_numeric(actual)) {
    # Converting every outcome to text can round a different double into a
    # declared class. Decode the small vocabulary and match numeric values.
    keys <- classes
    if (!.plain_numeric(keys)) {
      decimal <- sub(getOption("OutDec"), ".", labels, fixed = TRUE)
      keys <- suppressWarnings(as.numeric(decimal))
      # Preserve literal labels such as "01" and "1" as distinct classes.
      keys[!is.finite(keys) | as.character(keys) != labels] <- NA_real_
    }
    index <- match(actual, keys)
  } else if (is.factor(actual)) {
    index <- .renumber(as.integer(actual), match(levels(actual), labels))
  } else {
    index <- match(as.character(actual), labels)
  }
  if (anyNA(actual)) index[is.na(actual)] <- NA_integer_
  if (anyNA(index) && any(is.na(index) & !is.na(actual))) stop("Unknown class in actual")
  list(index = index, columns = match(labels, columns), labels = labels)
}

# Look codes up in `to`, unless that would return the same codes.
.renumber <- function(codes, to) if (identical(to, seq_along(to))) codes else to[codes]

# Return the joint row scan with the class map. Probability rows also carry
# the observed-class probability in `predicted` for the log loss.
.class_inputs <- function(actual, predicted, classes, na_rm, probability, weights = NULL,
                          group = NULL) {
  actual <- .values(actual)
  if (!.label_vector(actual) || (is.double(actual) && any(is.infinite(actual))))
    stop("actual must contain finite class labels")
  if (length(actual) > .Machine$integer.max) stop("Unsupported input length")
  if (is.data.frame(predicted)) {
    if (!all(vapply(predicted, .plain_numeric, logical(1))))
      stop("Expected numeric prediction columns")
    if (!probability) predicted <- as.matrix(predicted)
  }
  if ((!is.data.frame(predicted) &&
       (!is.matrix(predicted) || is.object(predicted) || !is.numeric(predicted))) ||
      nrow(predicted) != length(actual) || ncol(predicted) < 2L)
    stop("Expected a numeric matrix with one row per outcome and at least two columns")
  map <- .class_map(actual, colnames(predicted), ncol(predicted), classes)
  if (probability) {
    # Keep missing outcomes in the joint mask. A placeholder column allows
    # full validation of their rows without inventing another class.
    column <- .renumber(map$index, map$columns)
    observed <- rep.int(1L, length(actual))
    if (anyNA(column)) {
      observed[is.na(column)] <- NA_integer_
      column[is.na(column)] <- 1L
    }
    selected <- observed_probabilities_(column, predicted)
  } else {
    selected <- complete_rows_(predicted)
    observed <- map$index
  }
  d <- .metric_inputs(observed, selected, "regression", weights, group, na_rm = na_rm)
  c(d, list(index = map$index, classes = map$labels, columns = map$columns,
            scores = predicted))
}
