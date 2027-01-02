#' Evaluate several metrics in one call
#'
#' @description Validate the rows once, then return the requested scalars,
#'   detail tables and the reason for each undefined result. Each value
#'   matches the separate function of the same name on the same inputs.
#' @param actual Outcomes, one per row. Binary for \code{binaryMetrics}.
#'   \code{modelMetrics} also accepts class labels with class columns.
#' @param predicted A numeric vector with one score or event probability per row.
#'   For \code{modelMetrics}, a matrix or data frame with one column per class
#'   requests a multiclass report.
#' @param metrics Distinct names of the scalars to return, in column order.
#'   See Details for the choices.
#' @param ... For \code{modelMetrics}, \code{metrics} and the options of
#'   \code{binaryMetrics} or of a multiclass report. Otherwise reserved.
#'   Supply options by name.
#' @param cutoff One cutoff for the decision metrics and confusion matrix.
#' @param thresholds Optional cutoffs for \code{details$thresholds}. The
#'   table keeps their order and duplicates.
#' @param details Optional tables, any of \code{"confusion"}, \code{"curves"},
#'   \code{"gains"} and \code{"deciles"}.
#' @param event Event label. Defaults to 1, TRUE or the second factor level.
#'   For text labels it is the second in sorted order. Name the event if
#'   capitals or the locale could change that order, and for other numeric codes.
#' @param weights Optional finite nonnegative case weights, one per row.
#' @param na_rm If TRUE, omit a row from every result when its outcome,
#'   prediction or weight is missing. The default raises an error.
#' @param inclusive If TRUE, a score equal to a cutoff predicts the event.
#' @param direction Use "lower" if smaller scores indicate the event.
#'   Probabilities require "higher".
#' @param type Use "probability" for event probabilities in [0, 1]. Required
#'   for \code{brier} and \code{logLoss}. The default "score" accepts any
#'   finite values.
#' @param beta Positive weight on recall for \code{fScore}.
#' @param fpr_range Increasing false positive rates in [0, 1] for \code{pauc}.
#' @details \code{modelMetrics} chooses the report from \code{predicted}. It
#'   passes a vector to \code{binaryMetrics} and returns a multiclass report
#'   for class columns. Use the individual functions for fitted models.
#'
#'   Choose from these metrics for a binary outcome.
#'   \describe{
#'     \item{Ranking}{\code{auc}, \code{gini}, \code{somers_d}, and the
#'       \code{\link{ranking_curves}} scalars \code{pauc}, \code{ks},
#'       \code{ks_signed}, \code{ks_threshold}, \code{average_precision}
#'       and \code{pr_auc_trapezoid}.}
#'     \item{Probability}{\code{brier} and \code{logLoss}.}
#'     \item{Decisions at a cutoff}{\code{accuracy}, \code{balancedAccuracy},
#'       \code{ce}, \code{precision}, \code{ppv}, \code{npv}, \code{recall},
#'       \code{sensitivity}, \code{tpr}, \code{specificity}, \code{tnr},
#'       \code{fpr}, \code{fnr}, \code{f1Score}, \code{fScore}, \code{mcc},
#'       \code{kappa}, \code{youdenJ}, \code{jaccard}, \code{lrPlus},
#'       \code{lrMinus} and \code{diagnosticOdds}. Here \code{ce} compares
#'       scores with the cutoff, never literal labels.}
#'   }
#'   An option that cannot affect the request is an error. For example,
#'   \code{cutoff} requires a decision metric or the confusion matrix.
#'
#'   Scores are not sorted for decisions at one cutoff or for probability
#'   losses. Curves, gains and \code{thresholds} share one ordering.
#' @section Multiclass reports:
#'   With class columns, \code{modelMetrics} accepts \code{metrics},
#'   \code{details}, \code{weights}, \code{na_rm} and \code{type} as above,
#'   and two more options.
#'   \describe{
#'     \item{\code{classes}}{The complete class order, as in \code{\link{mauc}}.
#'       Named columns always match by label. Unnamed columns require it.}
#'     \item{\code{average}}{How \code{mauc} combines the class areas, either
#'       \code{"macro"} (default) or \code{"prevalence"}.}
#'   }
#'   The metrics are \code{mauc}, the average one-vs-rest AUC, and
#'   \code{mlogLoss}. The log loss requires \code{type = "probability"}, which
#'   checks that every row sums to one. The one detail table is
#'   \code{"by_class"}, with the label, retained rows, retained weight and AUC
#'   of each class. Options for binary decisions and curves are errors.
#'
#'   If a class is absent or is the only one present, its AUC and \code{mauc}
#'   are \code{NA} with the reason \code{one_class}. Request \code{"by_class"}
#'   to see which class. The log loss is still returned.
#' @return A list with three elements.
#'   \describe{
#'     \item{summary}{A one-row data frame with \code{n_input},
#'       \code{n_retained}, \code{weight_sum} and the requested metrics.}
#'     \item{details}{A named list of the requested tables. \code{confusion}
#'       is the named matrix from \code{\link{confusionMatrix}}, \code{curves}
#'       the points from \code{\link{ranking_curves}}, and \code{gains} and
#'       \code{deciles} the tables from \code{\link{gains_table}}.
#'       \code{thresholds} has the weighted counts and each requested
#'       decision metric at every cutoff. A multiclass report can hold
#'       \code{by_class}.}
#'     \item{diagnostics}{\code{rows} gives the input, retained and dropped
#'       row counts and the retained weight. \code{undefined} names the table,
#'       row, metric and reason for each \code{NA}. The reasons are
#'       \code{empty}, \code{zero_weight}, \code{one_class} and
#'       \code{zero_denominator}, in that order of priority.}
#'   }
#'   Undefined results do not raise warnings. Zero-weight rows count as
#'   retained.
#' @examples
#' y <- c(0, 1, 0, 1)
#' p <- c(.1, .5, .5, .9)
#' z <- modelMetrics(y, p, c("auc", "recall", "brier"), type = "probability",
#'                   thresholds = c(.5, .2))
#' z$summary  # AUC 0.875, recall 0.5, Brier score 0.13
#' z$details$thresholds
#'
#' # Precision has no denominator when no score clears the cutoff.
#' modelMetrics(y, p, c("precision", "recall"), cutoff = .95)$diagnostics$undefined
#'
#' # Supply one named column per class for a multiclass report.
#' y <- c("a", "a", "b", "c")
#' p <- cbind(a = c(.7, .3, .2, .4), b = c(.2, .5, .6, .2), c = c(.1, .2, .2, .4))
#' z <- modelMetrics(y, p, c("mauc", "mlogLoss"), type = "probability",
#'                   details = "by_class")
#' z$summary           # macro AUC 11/12, log loss 0.747
#' z$details$by_class  # AUC 0.75 for a, then 1 for b and c
#' @seealso \code{\link{threshold_diagnostics}}, \code{\link{ranking_curves}},
#'   \code{\link{gains_table}}, \code{\link{mauc}}, \code{\link{mlogLoss}}
#' @export
modelMetrics <- function(actual, predicted, ...) {
  if (missing(predicted)) .need_predictions("modelMetrics", actual)
  if (is.null(dim(predicted))) binaryMetrics(actual, predicted, ...) else
    .class_report(actual, predicted, ...)
}

#' @rdname modelMetrics
#' @export
binaryMetrics <- function(actual, predicted, metrics = character(), ..., cutoff = .5,
                          thresholds = NULL, details = character(), event = NULL,
                          weights = NULL, na_rm = FALSE, inclusive = FALSE,
                          direction = "higher", type = "score", beta = 1,
                          fpr_range = c(0, 1)) {
  if (missing(predicted)) .need_predictions("binaryMetrics", actual)
  if (!is.null(dim(predicted)))
    stop("binaryMetrics() needs one score vector. Use modelMetrics() for class columns.")
  supplied <- names(match.call())
  .check_family(.class_report, binaryMetrics, supplied, "one score vector")
  .check_dots(...)
  .check_decision(cutoff, inclusive, direction, type)
  if (length(cutoff) != 1L) stop("Supply one cutoff. Use thresholds to compare several")
  if (!is.null(thresholds)) .check_decision(thresholds, inclusive, direction, type)
  .check_beta(beta)
  .check_fpr_range(fpr_range)
  plan <- .report_plan(metrics, details, !is.null(thresholds), type, supplied)

  lower <- direction == "lower"
  d <- .metric_inputs(actual, predicted, type, weights, event = event, na_rm = na_rm,
                      cutoff = if (plan$single) cutoff else NA_real_,
                      inclusive = inclusive, lower = lower, mask = plan$rows)
  # A reason that applies to every metric, then one for class comparisons.
  reason <- .row_reason(d)
  ranking <- if (is.na(reason) && (!d$positive || !d$negative)) "one_class" else reason
  ordered <- NULL
  blocks <- plan$blocks && is.na(ranking)
  if (blocks || !is.null(thresholds))
    ordered <- .order_scores(d, lower, as.numeric(thresholds), inclusive, blocks,
                             blocks && plan$gains)
  curve <- if (blocks) .curve_summary(ordered$blocks, direction, fpr_range) else .empty_curve()

  value <- function(name) {
    if (name %in% names(.decision_names)) return(.named_decision(name, d$cells, beta))
    if (!is.na(if (name %in% .loss_names) reason else ranking)) return(NA_real_)
    switch(name,
      brier = residual_means_(d$actual, d$predicted, d$weights, d$keep, d$weight_sum,
                              FALSE, TRUE, FALSE)[["brier"]],
      logLoss = .observed_loss(d),
      auc = area,
      gini = , somers_d = 2 * area - 1,
      curve[[name]])
  }
  area <- NA_real_
  if (blocks) {
    area <- curve$auc
  } else if (any(metrics %in% .pair_names) && is.na(ranking)) {
    use <- .compact_rows(d)
    area <- .pair_auc(use$actual, if (lower) -use$predicted else use$predicted, use$weights)
  }
  scalars <- lapply(metrics, value)
  names(scalars) <- metrics

  tables <- lapply(details, function(name) switch(name,
    confusion = .cell_matrix(d$cells, TRUE),
    curves = curve$points,
    .gains_summary(ordered$blocks)[[if (name == "gains") "points" else "deciles"]]))
  names(tables) <- details
  decisions <- intersect(metrics, names(.decision_names))
  if (!is.null(thresholds)) {
    columns <- lapply(decisions, .named_decision, cells = ordered$counts, beta = beta)
    names(columns) <- decisions
    colnames(ordered$counts) <- c("tp", "fp", "fn", "tn")
    tables$thresholds <- data.frame(c(list(cutoff = as.numeric(thresholds)),
                                      as.data.frame(ordered$counts), columns))
  }

  # A missing class explains a gap before an individual denominator does.
  explain <- if (is.na(ranking)) "zero_denominator" else ranking
  .report(length(actual), d, scalars, tables,
          rbind(.undefined_cells("summary", scalars, explain),
                .undefined_cells("thresholds", tables$thresholds[decisions], explain)))
}

# Class columns share one scan and one row mask. Each class then orders its
# own score column, as in mauc().
.class_report <- function(actual, predicted, metrics = character(), ..., classes = NULL,
                          average = "macro", details = character(), weights = NULL,
                          na_rm = FALSE, type = "score") {
  if (!isTRUE(ncol(predicted) > 1L))
    stop("Supply a vector for one score column, or a matrix with one column per class")
  supplied <- names(match.call())
  .check_family(binaryMetrics, .class_report, supplied, "class columns")
  .check_dots(...)
  .check_type(type)
  .check_average(average)
  .check_request(metrics, details, c("mauc", "mlogLoss"), "by_class", " for class columns")
  if ("average" %in% supplied && !"mauc" %in% metrics)
    stop("average does not apply to the requested results")
  if ("mlogLoss" %in% metrics && type != "probability")
    stop('mlogLoss requires type = "probability"')

  d <- .class_inputs(actual, predicted, classes, na_rm, type == "probability", weights)
  reason <- .row_reason(d)
  by_class <- "by_class" %in% details
  areas <- if (by_class || "mauc" %in% metrics) .class_areas(d)
  scalars <- lapply(metrics, function(name) {
    if (name == "mauc") .mean_area(areas, average) else
      if (is.na(reason)) .observed_loss(d) else NA_real_
  })
  names(scalars) <- metrics
  tables <- list()
  names(tables) <- character()
  if (by_class) {
    class <- factor(d$classes[d$index[d$keep]], levels = d$classes)
    n <- tabulate(class, length(d$classes))
    mass <- if (is.null(weights)) n else
      vapply(split(weights[d$keep], class), sum, numeric(1))
    tables$by_class <- data.frame(class = d$classes, n_retained = n, weight_sum = as.numeric(mass),
                                  auc = unname(areas$auc), stringsAsFactors = FALSE)
  }
  # With positive weight present, only an absent or sole class leaves a gap.
  explain <- if (is.na(reason)) "one_class" else reason
  .report(length(actual), d, scalars, tables,
          rbind(.undefined_cells("summary", scalars, explain),
                .undefined_cells("by_class", tables$by_class["auc"], explain)))
}

.report <- function(n, d, scalars, tables, undefined) {
  rows <- data.frame(n_input = n, n_retained = d$n_retained, n_dropped = n - d$n_retained,
                     weight_sum = d$weight_sum)
  list(summary = data.frame(c(rows[c("n_input", "n_retained", "weight_sum")], scalars)),
       details = tables, diagnostics = list(rows = rows, undefined = undefined))
}

.row_reason <- function(d) {
  if (!d$n_retained) "empty" else if (!d$weight_sum) "zero_weight" else NA_character_
}

# Public decision names and the shared cell formula behind each one.
.decision_names <- c(
  accuracy = "accuracy", balancedAccuracy = "balanced_accuracy", ce = "ce",
  precision = "precision", ppv = "precision", npv = "npv", recall = "sensitivity",
  sensitivity = "sensitivity", tpr = "sensitivity", specificity = "specificity",
  tnr = "specificity", fpr = "fpr", fnr = "fnr", f1Score = "f1", fScore = "f1",
  mcc = "mcc", kappa = "kappa", youdenJ = "youden_j", jaccard = "jaccard",
  lrPlus = "lr_plus", lrMinus = "lr_minus", diagnosticOdds = "diagnostic_odds")
.pair_names <- c("auc", "gini", "somers_d")
.curve_names <- c("pauc", "ks", "ks_signed", "ks_threshold", "average_precision", "pr_auc_trapezoid")
.loss_names <- c("brier", "logLoss")
.detail_names <- c("confusion", "curves", "gains", "deciles")

# Name an option that belongs to the other kind of report.
.check_family <- function(other, own, supplied, input) {
  wrong <- intersect(setdiff(names(formals(other)), names(formals(own))), supplied)
  if (length(wrong)) stop(wrong[1L], " does not apply to ", input)
}

.check_request <- function(metrics, details, choices, tables, input = "", sweep = FALSE) {
  check <- function(x, label, allowed) {
    if (!is.character(x) || anyNA(x) || anyDuplicated(x))
      stop(label, " must be a character vector of distinct names")
    unknown <- setdiff(x, allowed)
    if (length(unknown))
      stop("Unknown ", label, input, ": ", paste(unknown, collapse = ", "), ". Choose from ",
           paste(allowed, collapse = ", "))
  }
  check(metrics, "metrics", choices)
  check(details, "details", tables)
  if (!length(metrics) && !length(details) && !sweep)
    stop("Request at least one result. Metrics: ", paste(choices, collapse = ", "),
         ". Details: ", paste(tables, collapse = ", "))
}

# Decide which intermediate results the request needs before reading a row.
.report_plan <- function(metrics, details, sweep, type, supplied) {
  .check_request(metrics, details,
                 c(.pair_names, .curve_names, .loss_names, names(.decision_names)),
                 .detail_names, sweep = sweep)
  losses <- any(metrics %in% .loss_names)
  if (losses && type != "probability") stop('brier and logLoss require type = "probability"')
  single <- any(metrics %in% names(.decision_names)) || "confusion" %in% details
  unused <- c(cutoff = !single, inclusive = !single && !sweep,
              beta = !"fScore" %in% metrics, fpr_range = !"pauc" %in% metrics)
  ignored <- intersect(names(unused)[unused], supplied)
  if (length(ignored)) stop(ignored[1L], " does not apply to the requested results")
  gains <- any(c("gains", "deciles") %in% details)
  blocks <- gains || "curves" %in% details || any(metrics %in% .curve_names)
  list(single = single, gains = gains, blocks = blocks,
       rows = sweep || blocks || losses || any(metrics %in% .pair_names))
}

.named_decision <- function(name, cells, beta) {
  .cell_metric(.decision_names[[name]], cells[, 1L], cells[, 2L], cells[, 3L], cells[, 4L],
               if (name == "fScore") beta else 1)
}

.undefined_cells <- function(table, columns, reason) {
  rows <- lapply(columns, function(x) which(is.na(x)))
  n <- lengths(rows)
  data.frame(table = rep.int(table, sum(n)), row = as.integer(unlist(rows)),
             metric = rep.int(as.character(names(columns)), n),
             reason = rep.int(reason, sum(n)), stringsAsFactors = FALSE)
}
