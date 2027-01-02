.plain_numeric <- function(x) {
  !is.object(x) && is.null(dim(x)) && typeof(x) %in% c("integer", "double")
}

.flag <- function(x) {
  is.logical(x) && !is.object(x) && is.null(dim(x)) && length(x) == 1L && !is.na(x)
}

.label_vector <- function(x) {
  is.null(dim(x)) && (is.factor(x) || (!is.object(x) &&
    typeof(x) %in% c("character", "logical", "integer", "double")))
}

# Keep first-seen complete keys, including groups that lose all predictions.
.group_keys <- function(group, n, na_rm) {
  if (is.null(group)) return(list(id = NULL, keys = data.frame(row.names = 1L)))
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
    values <- unique(x)
    if (any(is.infinite(values))) stop("Nonfinite group key ", names(group)[j])
    code <- match(x, values[!is.na(values)])
    if (!na_rm && anyNA(code))
      stop("Missing ", names(group)[j], " at row ", which(is.na(code))[1L])
    id <- if (is.null(id)) code else .pair_codes(id, code)
  }
  list(id = id, keys = group[match(seq_len(max(id, 0L, na.rm = TRUE)), id), , drop = FALSE])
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

# One index of retained rows per group, in original row order. The mask is NULL
# if the scan kept every row. Without groups, NULL then also stands for the index.
.group_rows <- function(d) {
  keep <- if (!is.null(d$keep)) which(d$keep)
  if (is.null(d$id)) return(list(keep))
  id <- .take(d$id, keep)
  groups <- structure(id, levels = as.character(seq_len(nrow(d$keys))), class = "factor")
  unname(split(if (is.null(keep)) seq_along(id) else keep, groups))
}

.take <- function(x, rows) if (is.null(rows)) x else x[rows]

# data.frame() checks and converts each column, which costs more than the
# calculation on small inputs. Use this for aligned plain columns.
.frame <- function(columns) {
  structure(columns, row.names = .set_row_names(length(columns[[1L]])), class = "data.frame")
}

# Copy each group's rows once for the scalar kernels. An ungrouped request
# uses the inputs and mask in place.
.group_parts <- function(d, rows) {
  if (is.null(d$id)) return(list(d))
  lapply(seq_along(rows), function(g) {
    i <- rows[[g]]
    list(actual = d$actual[i], predicted = d$predicted[i], weights = d$weights[i],
         keep = NULL, n_retained = length(i), weight_sum = d$weight_sum[g])
  })
}

.metric_inputs <- function(actual, predicted, kind, weights = NULL, group = NULL,
                           event = NULL, na_rm = FALSE, cutoff = NA_real_,
                           inclusive = FALSE, lower = FALSE, mask = FALSE) {
  if (!.flag(na_rm)) stop("na_rm must be a single logical value")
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
    if (!.plain_numeric(predicted) && !(is.logical(predicted) && !is.object(predicted) &&
                                        is.null(dim(predicted))))
      stop("predicted must be a numeric vector")
    if (kind %in% c("score", "probability")) actual <- .binary_truth(actual, event)
    else if (!.plain_numeric(actual)) stop("actual must be a numeric vector")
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
  if (!setequal(columns, labels) || (is.factor(actual) && !setequal(levels(actual), labels)))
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
  } else {
    index <- match(as.character(actual), labels)
  }
  index[is.na(actual)] <- NA_integer_
  if (any(is.na(index) & !is.na(actual))) stop("Unknown class in actual")
  list(index = index, columns = match(labels, columns), labels = labels)
}

# Return the joint row scan with the class map. Probability rows also carry
# the observed-class probability in `predicted` for the log loss.
.class_inputs <- function(actual, predicted, classes, na_rm, probability, weights = NULL,
                          group = NULL) {
  if (!.label_vector(actual) || any(is.infinite(actual)))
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
    column <- map$columns[map$index]
    column[is.na(column)] <- 1L
    selected <- observed_probabilities_(column, predicted)
    observed <- rep.int(1L, length(actual))
    observed[is.na(map$index)] <- NA_integer_
  } else {
    if (any(is.infinite(predicted))) stop("predicted must be finite")
    selected <- rep.int(0L, nrow(predicted))
    selected[rowSums(is.na(predicted)) > 0] <- NA_integer_
    observed <- map$index
  }
  d <- .metric_inputs(observed, selected, "regression", weights, group, na_rm = na_rm)
  c(d, list(index = map$index, classes = map$labels, columns = map$columns,
            scores = predicted))
}
