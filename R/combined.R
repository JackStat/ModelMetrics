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
#'   \code{"gains"}, \code{"deciles"} and \code{"calibration"}. With
#'   \code{group_by}, also \code{"overall"}.
#' @param event Event label. Defaults to 1, TRUE or the second factor level.
#'   For text labels it is the second in sorted order. Name the event if
#'   capitals or the locale could change that order, and for other numeric codes.
#' @param weights Optional finite nonnegative case weights, one per row.
#' @param group_by Optional data frame with one row per outcome and one named
#'   column per key, such as \code{loans[c("vintage", "channel")]}.
#' @param na_rm If TRUE, omit a row from every result when its outcome,
#'   prediction, weight or group key is missing. The default raises an error.
#' @param inclusive If TRUE, a score equal to a cutoff predicts the event.
#' @param direction Use "lower" if smaller scores indicate the event.
#'   Probabilities require "higher".
#' @param type Use "probability" for event probabilities in [0, 1]. Required
#'   for losses and calibration. The default "score" accepts any finite values.
#' @param beta Positive weight on recall for \code{fScore}.
#' @param fpr_range Increasing false positive rates in [0, 1] for \code{pauc}.
#' @param bins Increasing edges from 0 to 1 for \code{ece} and
#'   \code{"calibration"}, as in \code{\link{calibration_table}}.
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
#'     \item{Probability}{\code{brier}, \code{logLoss}, and the
#'       \code{\link{calibration_table}} scalars \code{ece} and \code{oe}.}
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
#'   Scores are not sorted for decisions, \code{thresholds}, probability losses
#'   or calibration. Curves and gains share one ordering.
#' @section Groups:
#'   \code{group_by} scores each observed combination of keys separately, in
#'   the order the combinations first appear. The key columns come first in
#'   \code{summary}, in each detail table and in \code{diagnostics}. A group
#'   stays in the report even if every one of its rows is omitted. Rows with a
#'   missing key belong to no group, and \code{diagnostics$missing_keys} counts
#'   them. The event and class order come from the whole input.
#'
#'   \code{confusion} becomes a data frame with one row of \code{tp},
#'   \code{fp}, \code{fn} and \code{tn} per group. \code{"overall"} adds
#'   three ways to summarize all groups.
#'   \describe{
#'     \item{\code{pooled}}{The metric on all retained rows together. A pooled
#'       AUC also compares events with non-events from other groups.}
#'     \item{\code{macro}}{The mean of the group values, counting every group
#'       equally.}
#'     \item{\code{weighted}}{The mean of the group values, weighted by
#'       retained weight. Groups without weight do not count.}
#'   }
#'   These can differ widely. In the example, scores rank perfectly within
#'   each vintage, but the vintages sit at different levels. Both means of AUC
#'   are 1 and the pooled AUC is 0.75. A mean is \code{NA} if any group it
#'   counts is undefined.
#' @section Multiclass reports:
#'   With class columns, \code{modelMetrics} accepts \code{metrics},
#'   \code{details}, \code{weights}, \code{group_by}, \code{na_rm} and
#'   \code{type} as above, and two more options.
#'   \describe{
#'     \item{\code{classes}}{The complete class order, as in \code{\link{mauc}}.
#'       Named columns always match by label. Unnamed columns require it.}
#'     \item{\code{average}}{How \code{mauc} combines the class areas, either
#'       \code{"macro"} (default) or \code{"prevalence"}.}
#'   }
#'   The metrics are \code{mauc}, the average one-vs-rest AUC, and
#'   \code{mlogLoss}. The log loss requires \code{type = "probability"}, which
#'   checks that every row sums to one. The detail tables are
#'   \code{"by_class"}, with the label, retained rows, retained weight and AUC
#'   of each class, and \code{"overall"} for groups. Options for binary
#'   decisions and curves are errors.
#'
#'   If a class is absent or is the only one present, its AUC and \code{mauc}
#'   are \code{NA} with the reason \code{one_class}. Request \code{"by_class"}
#'   to see which class. The log loss is still returned.
#' @return A list with three elements.
#'   \describe{
#'     \item{summary}{A data frame with \code{n_input}, \code{n_retained},
#'       \code{weight_sum} and the requested metrics. It has one row, or one
#'       per group.}
#'     \item{details}{A named list of the requested tables. \code{confusion}
#'       is the named matrix from \code{\link{confusionMatrix}}, \code{curves}
#'       the points from \code{\link{ranking_curves}}, \code{gains} and
#'       \code{deciles} the tables from \code{\link{gains_table}}, and
#'       \code{calibration} the bins from \code{\link{calibration_table}}.
#'       \code{thresholds} has the weighted counts and each requested
#'       decision metric at every cutoff. A multiclass report can hold
#'       \code{by_class}.}
#'     \item{diagnostics}{\code{rows} gives the input, retained and dropped
#'       row counts and the retained weight. \code{undefined} names the table,
#'       row, metric and reason for each undefined metric. The reasons are
#'       \code{empty}, \code{zero_weight}, \code{one_class} and
#'       \code{zero_denominator}, in that order of priority. Decile bands and
#'       calibration bins without cases are \code{NA} in their own tables and
#'       are not listed.
#'       \code{missing_keys} is present with \code{group_by}.}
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
#' # Compare forecasts with event rates in two fixed bins.
#' z <- modelMetrics(y, p, c("ece", "oe"), type = "probability",
#'                   details = "calibration", bins = c(0, .5, 1))
#' z$summary              # ECE 0.05, two events against two expected
#' z$details$calibration
#'
#' # Compare vintages. Each ranks perfectly, but their score levels differ.
#' loans <- data.frame(default = c(0, 1, 0, 1), score = c(.1, .2, .8, .9),
#'                     vintage = c("A", "A", "B", "B"))
#' z <- modelMetrics(loans$default, loans$score, "auc",
#'                   group_by = loans["vintage"], details = "overall")
#' z$summary          # AUC 1 in each vintage
#' z$details$overall  # pooled 0.75, both means 1
#'
#' # Supply one named column per class for a multiclass report.
#' y <- c("a", "a", "b", "c")
#' p <- cbind(a = c(.7, .3, .2, .4), b = c(.2, .5, .6, .2), c = c(.1, .2, .2, .4))
#' z <- modelMetrics(y, p, c("mauc", "mlogLoss"), type = "probability",
#'                   details = "by_class")
#' z$summary           # macro AUC 11/12, log loss 0.747
#' z$details$by_class  # AUC 0.75 for a, then 1 for b and c
#' @seealso \code{\link{threshold_diagnostics}}, \code{\link{ranking_curves}},
#'   \code{\link{gains_table}}, \code{\link{calibration_table}},
#'   \code{\link{mauc}}, \code{\link{mlogLoss}}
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
                          weights = NULL, group_by = NULL, na_rm = FALSE, inclusive = FALSE,
                          direction = "higher", type = "score", beta = 1,
                          fpr_range = c(0, 1), bins = 0:10 / 10) {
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
  .check_bins(bins)
  plan <- .report_plan(metrics, details, !is.null(thresholds), type, !is.null(group_by), supplied)

  lower <- direction == "lower"
  d <- .metric_inputs(actual, predicted, type, weights, group_by, event, na_rm,
                      cutoff = if (plan$single) cutoff else NA_real_,
                      inclusive = inclusive, lower = lower, mask = plan$rows)

  # Every step returns one value or table per group. No groups means one.
  score <- function(d, details, thresholds) {
    # A reason that applies to every metric, then one for class comparisons.
    reason <- .row_reason(d)
    ranking <- reason
    ranking[is.na(reason) & (!d$positive | !d$negative)] <- "one_class"
    ranked <- is.na(ranking)
    groups <- seq_along(reason)
    each <- function(valid, f)
      vapply(groups, function(g) if (valid[g]) f(g) else NA_real_, numeric(1))

    gains <- any(c("gains", "deciles") %in% details)
    blocks <- any(ranked) &&
      (gains || "curves" %in% details || any(metrics %in% .curve_names))
    rows <- if (plan$rows) .group_rows(d)
    ordered <- if (blocks || !is.null(thresholds))
      .order_scores(d, lower, as.numeric(thresholds), inclusive, blocks, blocks && gains, rows)
    curves <- if (blocks) lapply(groups, function(g)
      if (ranked[g]) .curve_summary(ordered$blocks[[g]], direction, fpr_range, "curves" %in% details)
      else .empty_curve())
    pairs <- any(metrics %in% .pair_names)
    parts <- if (any(metrics %in% .loss_names) || (pairs && !blocks)) .group_parts(d, rows)
    area <- if (pairs) each(ranked, function(g) {
      if (blocks) return(curves[[g]]$auc)
      use <- .compact_rows(parts[[g]])
      .pair_auc(use$actual, if (lower) -use$predicted else use$predicted, use$weights)
    })
    calibration <- if (any(metrics %in% .calibration_names) || "calibration" %in% details)
      .calibration(d, bins, rows, "calibration" %in% details)
    scalars <- lapply(metrics, function(name) {
      if (name %in% names(.decision_names)) return(.named_decision(name, d$cells, beta))
      switch(name,
        ece = , oe = calibration[[name]],
        brier = each(is.na(reason), function(g) {
          x <- parts[[g]]
          residual_means_(x$actual, x$predicted, x$weights, x$keep, x$weight_sum,
                          FALSE, TRUE, FALSE)[["brier"]]
        }),
        logLoss = each(is.na(reason), function(g) .observed_loss(parts[[g]])),
        auc = area,
        gini = , somers_d = 2 * area - 1,
        each(ranked, function(g) curves[[g]][[name]]))
    })
    names(scalars) <- metrics

    lift <- if (gains) lapply(groups, function(g)
      .gains_summary(if (ranked[g]) ordered$blocks[[g]]))
    tables <- lapply(details, function(name) switch(name,
      confusion = if (is.null(d$id)) list(data = .cell_matrix(d$cells, TRUE)) else
        list(group = groups, data = .cell_frame(d$cells)),
      curves = .stack_groups(lapply(curves, `[[`, "points"), .empty_curve()$points),
      calibration = list(group = rep(groups, each = length(bins) - 1L), data = calibration$bins),
      .stack_groups(lapply(lift, `[[`, if (name == "gains") "points" else "deciles"),
                    .gains_summary(NULL)[[if (name == "gains") "points" else "deciles"]])))
    names(tables) <- details
    # A missing class explains a gap before an individual denominator does.
    # Calibration never needs both classes.
    ranking[ranked] <- "zero_denominator"
    if (!is.null(thresholds)) {
      decisions <- intersect(metrics, names(.decision_names))
      columns <- lapply(decisions, .named_decision, cells = ordered$counts, beta = beta)
      names(columns) <- decisions
      cuts <- rep(as.numeric(thresholds), length(groups))
      group <- rep(groups, each = length(thresholds))
      tables$thresholds <- list(
        group = group, gaps = decisions, why = ranking[group],
        data = data.frame(c(list(cutoff = cuts), .cell_frame(ordered$counts), columns)))
    }
    why <- rep(list(ranking), length(metrics))
    why[metrics %in% .calibration_names] <-
      list(replace(reason, is.na(reason), "zero_denominator"))
    list(scalars = scalars, why = why, tables = tables)
  }
  .report(length(actual), d, score, details, thresholds)
}

# Class columns share one scan and one row mask. Within a group, each class
# orders its own score column, as in mauc().
.class_report <- function(actual, predicted, metrics = character(), ..., classes = NULL,
                          average = "macro", details = character(), weights = NULL,
                          group_by = NULL, na_rm = FALSE, type = "score") {
  if (!isTRUE(ncol(predicted) > 1L))
    stop("Supply a vector for one score column, or a matrix with one column per class")
  supplied <- names(match.call())
  .check_family(binaryMetrics, .class_report, supplied, "class columns")
  .check_dots(...)
  .check_type(type)
  .check_average(average)
  .check_request(metrics, details, c("mauc", "mlogLoss"), c("by_class", "overall"),
                 !is.null(group_by), " for class columns")
  if ("average" %in% supplied && !"mauc" %in% metrics)
    stop("average does not apply to the requested results")
  if ("mlogLoss" %in% metrics && type != "probability")
    stop('mlogLoss requires type = "probability"')

  d <- .class_inputs(actual, predicted, classes, na_rm, type == "probability", weights, group_by)
  score <- function(d, details, thresholds) {
    reason <- .row_reason(d)
    groups <- seq_along(reason)
    rows <- .group_rows(d)
    by_class <- "by_class" %in% details
    areas <- if (by_class || "mauc" %in% metrics) lapply(rows, .class_areas, d = d)
    parts <- if ("mlogLoss" %in% metrics) .group_parts(d, rows)
    scalars <- lapply(metrics, function(name) {
      if (name == "mauc") return(vapply(areas, .mean_area, numeric(1), average = average))
      vapply(groups, function(g) if (is.na(reason[g])) .observed_loss(parts[[g]]) else NA_real_,
             numeric(1))
    })
    names(scalars) <- metrics
    # With positive weight present, only an absent or sole class leaves a gap.
    reason[is.na(reason)] <- "one_class"
    tables <- list()
    names(tables) <- character()
    if (by_class) {
      k <- length(d$classes)
      pieces <- lapply(groups, function(g) {
        class <- structure(.take(d$index, rows[[g]]), levels = d$classes, class = "factor")
        n <- tabulate(class, k)
        mass <- if (is.null(d$weights)) n else
          vapply(split(.take(d$weights, rows[[g]]), class), sum, numeric(1))
        data.frame(class = d$classes, n_retained = n, weight_sum = as.numeric(mass),
                   auc = unname(areas[[g]]$auc), stringsAsFactors = FALSE)
      })
      empty <- data.frame(class = character(), n_retained = integer(), weight_sum = numeric(),
                          auc = numeric(), stringsAsFactors = FALSE)
      tables$by_class <- .stack_groups(pieces, empty)
      tables$by_class[c("gaps", "why")] <- list("auc", reason[tables$by_class$group])
    }
    list(scalars = scalars, why = rep(list(reason), length(metrics)), tables = tables)
  }
  .report(length(actual), d, score, details)
}

# Assemble one report from `score`. It returns the scalars with the reason for
# any gap in each group, and tables with the group index of each row. A table
# that can hold undefined metrics names them in `gaps` and explains them in `why`.
.report <- function(n, d, score, details, thresholds = NULL) {
  keys <- d$keys
  grouped <- !is.null(d$id)
  z <- score(d, setdiff(details, "overall"), thresholds)
  groups <- seq_along(d$n_retained)
  if ("overall" %in% details)
    z$tables$overall <- .overall(z, score(.pool_groups(d), character(), NULL), d$weight_sum)
  tables <- z$tables[c(details, if (!is.null(thresholds)) "thresholds")]

  gaps <- function(table, columns, why, group) {
    x <- .undefined_cells(table, columns, why)
    .with_keys(keys, group[x$row], x)
  }
  undefined <- c(list(gaps("summary", z$scalars, z$why, groups)), lapply(names(tables), function(name) {
    x <- tables[[name]]
    gaps(name, if (length(x$gaps)) x$data[x$gaps], x$why, x$group)
  }))
  size <- if (grouped) tabulate(d$id, length(groups)) else n
  rows <- data.frame(n_input = size, n_retained = d$n_retained, n_dropped = size - d$n_retained,
                     weight_sum = d$weight_sum)
  summary <- data.frame(c(rows[c("n_input", "n_retained", "weight_sum")], z$scalars))
  list(summary = .with_keys(keys, groups, summary),
       details = lapply(tables, function(x)
         if (is.null(x$group) || anyNA(x$group)) x$data else .with_keys(keys, x$group, x$data)),
       diagnostics = c(list(rows = .with_keys(keys, groups, rows), undefined = do.call(rbind, undefined)),
                       if (grouped) list(missing_keys = sum(is.na(d$id)))))
}

.with_keys <- function(keys, group, table) {
  if (!length(keys)) return(table)
  clash <- intersect(names(keys), names(table))
  if (length(clash))
    stop("group_by column ", clash[1L], " has the name of a report column. Rename it")
  data.frame(keys[group, , drop = FALSE], table, row.names = NULL, check.names = FALSE,
             stringsAsFactors = FALSE)
}

# Bind one table per group and keep the group of each row.
.stack_groups <- function(pieces, empty) {
  if (!length(pieces)) return(list(group = integer(), data = empty))
  list(group = rep(seq_along(pieces), vapply(pieces, nrow, integer(1))),
       data = if (length(pieces) == 1L) pieces[[1L]] else do.call(rbind, pieces))
}

# Treat every retained row as one group, under the same mask.
.pool_groups <- function(d) {
  d["id"] <- list(NULL)
  d$keys <- data.frame(row.names = 1L)
  for (name in c("n_retained", "weight_sum", "positive", "negative")) d[[name]] <- sum(d[[name]])
  if (!is.finite(d$weight_sum)) stop("Weight sum overflow")
  d$cells <- matrix(colSums(d$cells), 1L)
  d
}

# Pooled values compare rows across groups. The two means average the group
# values, equally or by retained weight, and need every group they count.
.overall <- function(z, pooled, weight) {
  order <- c("empty", "zero_weight", "one_class", "zero_denominator")
  counted <- weight > 0
  combine <- function(x, w) if (length(x)) sum(w / max(w) * x) / sum(w / max(w)) else NA_real_
  why <- Map(function(x, why, pooled) {
    blame <- function(bad) if (any(bad)) order[min(match(why[bad], order))] else pooled
    c(pooled, blame(is.na(x)), blame(is.na(x) & counted))
  }, z$scalars, z$why, pooled$why)
  data <- data.frame(c(list(aggregate = c("pooled", "macro", "weighted")), Map(function(x, all)
    c(all, combine(x, rep.int(1, length(x))), combine(x[counted], weight[counted])),
    z$scalars, pooled$scalars)), stringsAsFactors = FALSE)
  list(group = rep.int(NA_integer_, 3L), data = data, gaps = names(z$scalars), why = why)
}

.row_reason <- function(d) {
  reason <- rep.int(NA_character_, length(d$n_retained))
  reason[!d$weight_sum] <- "zero_weight"
  reason[!d$n_retained] <- "empty"
  reason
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
.calibration_names <- c("ece", "oe")
.detail_names <- c("confusion", "curves", "gains", "deciles", "calibration", "overall")

# Name an option that belongs to the other kind of report.
.check_family <- function(other, own, supplied, input) {
  wrong <- intersect(setdiff(names(formals(other)), names(formals(own))), supplied)
  if (length(wrong)) stop(wrong[1L], " does not apply to ", input)
}

.check_request <- function(metrics, details, choices, tables, grouped, input = "", sweep = FALSE) {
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
  if ("overall" %in% details && !(grouped && length(metrics)))
    stop("overall requires group_by and at least one metric")
}

# Decide which intermediate results the request needs before reading a row.
.report_plan <- function(metrics, details, sweep, type, grouped, supplied) {
  .check_request(metrics, details,
                 c(.pair_names, .curve_names, .loss_names, .calibration_names, names(.decision_names)),
                 .detail_names, grouped, sweep = sweep)
  forecasts <- intersect(c(metrics, details), c(.loss_names, .calibration_names, "calibration"))
  if (length(forecasts) && type != "probability")
    stop(forecasts[1L], ' requires type = "probability"')
  single <- any(metrics %in% names(.decision_names)) || "confusion" %in% details
  unused <- c(cutoff = !single, inclusive = !single && !sweep,
              beta = !"fScore" %in% metrics, fpr_range = !"pauc" %in% metrics,
              bins = !any(c("ece", "calibration") %in% c(metrics, details)))
  ignored <- intersect(names(unused)[unused], supplied)
  if (length(ignored)) stop(ignored[1L], " does not apply to the requested results")
  list(single = single, rows = sweep || length(forecasts) > 0L ||
         any(c("curves", "gains", "deciles") %in% details) ||
         any(metrics %in% c(.pair_names, .curve_names)))
}

.named_decision <- function(name, cells, beta) {
  .cell_metric(.decision_names[[name]], cells[, 1L], cells[, 2L], cells[, 3L], cells[, 4L],
               if (name == "fScore") beta else 1)
}

.cell_frame <- function(cells) {
  data.frame(tp = cells[, 1L], fp = cells[, 2L], fn = cells[, 3L], tn = cells[, 4L])
}

# Supply one reason per row, or a list with one such vector per column.
.undefined_cells <- function(table, columns, reason) {
  rows <- lapply(columns, function(x) which(is.na(x)))
  n <- lengths(rows)
  if (!is.list(reason)) reason <- rep(list(reason), length(columns))
  data.frame(table = rep.int(table, sum(n)), row = as.integer(unlist(rows)),
             metric = rep.int(as.character(names(columns)), n),
             reason = as.character(unlist(Map(`[`, reason, rows))), stringsAsFactors = FALSE)
}
