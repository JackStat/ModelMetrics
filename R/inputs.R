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
    stop("group must be an aligned data frame with unique named columns")
  absent <- logical(n)
  key <- numeric(n)
  capacity <- 1
  for (j in seq_along(group)) {
    x <- group[[j]]
    if (!is.atomic(x) || !is.null(dim(x)) || length(x) != n || is.complex(x))
      stop("group must contain aligned atomic vectors")
    if (any(is.infinite(x))) stop("Nonfinite group key ", names(group)[j])
    bad <- is.na(x)
    if (!na_rm && any(bad)) stop("Missing ", names(group)[j], " at row ", which(bad)[1L])
    absent <- absent | bad
    values <- unique(x)
    radix <- length(values)
    if (radix < 2L) next
    code <- match(x, values) - 1
    # Use integer codes, never the printed labels or rounded score values.
    if (capacity * radix > 2^53) {
      pairs <- paste(match(key, unique(key)), code)
      key <- match(pairs, unique(pairs)) - 1
      capacity <- n
    } else {
      key <- key * radix + code
      capacity <- capacity * radix
    }
  }
  key[absent] <- NA_real_
  first <- !absent & !duplicated(key)
  list(id = match(key, key[first]), keys = group[first, , drop = FALSE])
}

.metric_inputs <- function(actual, predicted, kind, weights = NULL, group = NULL,
                           event = NULL, na_rm = FALSE) {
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
  scan <- input_rows_(actual, predicted, weights, groups$id, nrow(groups$keys), kind, na_rm)
  c(list(actual = actual, predicted = predicted, weights = weights), groups, scan)
}

# Compact only for existing scalar kernels. Reports retain original row indices.
.scalar_inputs <- function(actual, predicted, kind, event = NULL,
                           weights = NULL, na_rm = FALSE) {
  if (!is.null(event) && !kind %in% c("score", "probability"))
    stop("event only applies to binary scores or probabilities")
  d <- .metric_inputs(actual, predicted, kind, weights, event = event, na_rm = na_rm)
  if (d$n_retained != length(actual) || (!is.null(weights) && any(weights == 0, na.rm = TRUE))) {
    take <- if (is.null(weights)) d$keep else d$keep & weights > 0
    d$actual <- d$actual[take]
    d$predicted <- d$predicted[take]
    if (!is.null(weights)) d$weights <- weights[take]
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

.decision_inputs <- function(actual, predicted, cutoff, event, na_rm) {
  if (!.plain_numeric(cutoff) || length(cutoff) != 1L || !is.finite(cutoff))
    stop("cutoff must be one finite number")
  .scalar_inputs(actual, predicted, "score", event = event, na_rm = na_rm)
}

# Resolve all columns before omission so a missing row cannot change class order.
.class_inputs <- function(actual, predicted, classes, na_rm, probability) {
  if (!.label_vector(actual) || any(is.infinite(actual)))
    stop("actual must contain finite class labels")
  if (is.data.frame(predicted)) {
    if (!all(vapply(predicted, .plain_numeric, logical(1))))
      stop("Expected numeric prediction columns")
    predicted <- as.matrix(predicted)
  }
  if (!is.matrix(predicted) || is.object(predicted) || !is.numeric(predicted) ||
      nrow(predicted) != length(actual) || ncol(predicted) < 2L)
    stop("Expected a numeric matrix with one row per outcome and at least two columns")
  columns <- colnames(predicted)
  if (!is.null(classes)) {
    if (!.label_vector(classes) || anyNA(classes) || any(is.infinite(classes)))
      stop("Invalid classes")
    classes <- as.character(classes)
    if (is.null(columns)) columns <- classes
  } else {
    classes <- if (is.factor(actual)) levels(actual) else as.character(sort(unique(actual)))
  }
  if (is.null(columns) || length(columns) != ncol(predicted) || anyNA(columns) ||
      any(!nzchar(columns)) || anyDuplicated(columns) || anyDuplicated(classes) ||
      !setequal(columns, classes) || (is.factor(actual) && !setequal(levels(actual), classes)))
    stop("Supply unique class column names or classes matching the full vocabulary")
  index <- match(as.character(actual), classes)
  index[is.na(actual)] <- NA_integer_  # as.character(NaN) is the string "NaN".
  if (any(is.na(index) & !is.na(actual))) stop("Unknown class in actual")
  if (any(is.infinite(predicted))) stop("predicted must be finite")
  if (probability) {
    if (any(predicted < 0 | predicted > 1, na.rm = TRUE))
      stop("Expected each probability in [0,1]")
    if (any(abs(rowSums(predicted) - 1) > 1e-12, na.rm = TRUE))
      stop("Each probability row must sum to one")
  }
  missing <- rowSums(is.na(predicted)) > 0
  marker <- rep.int(0L, nrow(predicted))
  marker[missing] <- NA_integer_
  d <- .metric_inputs(index, marker, "regression", na_rm = na_rm)
  list(actual = index[d$keep], predicted = predicted[d$keep, match(classes, columns), drop = FALSE])
}
