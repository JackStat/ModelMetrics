#' @useDynLib ModelMetrics
#' @importFrom Rcpp sourceCpp
NULL

#' Test data
#'
#' One hundred made-up rows with a binary outcome and two numeric predictors. The
#' examples and tests use them to fit small models.
#'
#' @format A data frame with 100 rows and 3 columns.
#' \describe{
#'   \item{y}{Binary outcome, an integer. 62 rows are 1 and 38 are 0.}
#'   \item{x1, x2}{Numeric predictors between about -2.6 and 3.3, centered near zero.}
#' }
#' @usage data(testDF)
#' @source Made up in 2016. The script wasn't kept.
#' @details Scores on the rows used to fit a model are better than the same model
#'   would get on new data, so keep some rows aside before you judge a model, as in the
#'   second example.
#' @examples
#' data(testDF)
#' str(testDF)
#' table(testDF$y)
#'
#' train <- seq_len(nrow(testDF)) %% 5 != 0
#' fit <- glm(y ~ x1 + x2, data = testDF[train, ], family = binomial())
#' auc(testDF$y[!train], predict(fit, testDF[!train, ], type = "response"))  # 0.969
#' @name testDF
#' @docType data
NULL

#' @title Multiclass Log Loss
#'
#' @description The average negative log of the probability given to the class that
#'   was observed. Lower is better.
#'
#' @param actual Observed classes, one per row, as numbers, text, logical values or a
#'   factor. Factors are matched by label.
#' @param predicted A matrix or data frame of probabilities, with one column for
#'   each class. Name the columns after the classes. Each row must add up to one,
#'   within 1e-6.
#' @param ... Not used. Options after this must be named.
#' @param classes All the classes, in order, including any that don't appear in
#'   \code{actual}. The default is the factor levels, or the observed labels in
#'   sorted order. Named columns are matched by name, so their order doesn't matter.
#'   If the columns have no names, give the classes in column order. Missing,
#'   repeated or unexpected column names cause an error.
#' @param na_rm If TRUE, drop rows with a missing outcome, prediction or weight. By
#'   default missing values cause an error.
#' @param weights Optional case weights, one per row. They must be finite and not
#'   negative.
#' @details Single-precision predictions are usually within the row-sum limit. With
#'   many hundreds of classes, divide each row by its sum first.
#'
#'   Probabilities are clipped to between 1e-15 and 1 - 1e-15 before taking
#'   the log, so a class that was given zero probability adds a large but finite
#'   loss. Every column is checked first, including in rows with zero weight.
#'
#'   \code{data.frame()} changes column names such as \code{1} to \code{X1}. Use
#'   \code{check.names = FALSE} to keep them. If your class codes have leading zeros,
#'   such as "01", store them as text.
#' @return The mean loss, in natural log units. It can be calculated even if some
#'   classes don't appear in \code{actual}. If there are no rows or the weights add
#'   up to zero, the result is NA with a warning.
#' @section Formula:
#' \deqn{L = -\frac{1}{n} \sum_{i=1}^{n} \ln p_{i,y_i}}{L = -mean(log(p[i, y[i]]))}
#'   \eqn{p_{i,y_i}}{p[i, y[i]]} is the probability that row \eqn{i} gives to its
#'   observed class. A model that gives \eqn{K} classes the same probability scores
#'   \eqn{\ln K}{log(K)}.
#' @references I. J. Good (1952). Rational Decisions. Journal of the Royal Statistical Society, Series B
#'   14, 107-114.
#'   \href{https://doi.org/10.1111/j.2517-6161.1952.tb00104.x}{10.1111/j.2517-6161.1952.tb00104.x}.
#'
#'   T. Gneiting and A. E. Raftery (2007). Strictly Proper Scoring Rules, Prediction, and
#'   Estimation. Journal of the American Statistical Association 102, 359-378.
#'   \href{https://doi.org/10.1198/016214506000001437}{10.1198/016214506000001437}.
#' @seealso \code{\link{mauc}}, \code{\link{logLoss}} and \code{\link{modelMetrics}}.
#' @examples
#' y <- c("a", "b", "c")
#' p <- cbind(b = c(.1, .7, .1), a = c(.8, .2, .2), c = c(.1, .1, .7))
#' mlogLoss(y, p)  # -(log(.8) + log(.7) + log(.7)) / 3 = 0.312
#' mlogLoss(y, unname(p), classes = c("b", "a", "c"))
#' @export

mlogLoss <- function(actual, predicted, ..., classes = NULL, na_rm = FALSE, weights = NULL) {
  .check_dots(...)
  d <- .class_inputs(actual, predicted, classes, na_rm, TRUE, weights)
  if (.undefined_input(d)) return(NA_real_)
  .observed_loss(d)
}

# The observed category is always the event. Reuse the compensated binary
# kernel on the selected probabilities, including its endpoint clipping.
.observed_loss <- function(d) {
  log_loss_(d$actual, d$predicted, d$weights, d$keep, d$weight_sum, FALSE)
}

#' @title Multiclass Area Under the Curve
#'
#' @description The AUC for each class against all the others, and the average of
#'   these.
#' @inheritParams mlogLoss
#' @param predicted A matrix or data frame of scores, with one column for each class.
#'   A higher score means the class is more likely. The scores don't have to be
#'   probabilities.
#' @param average Use "macro" (the default) to count every class equally in the
#'   average, or "prevalence" to weight each class by its share of the cases.
#' @return A list with \code{auc}, the AUC for each class, named and in class order,
#'   and \code{mauc}, their average. If a class doesn't appear in the data, or is the
#'   only one that does, its AUC can't be calculated. Its entry and the average are
#'   then NA, with a warning that names the class. The AUCs of the other classes are
#'   still returned.
#' @details For each class, its members are the events and everyone else is a
#'   non-event, and the AUC is calculated as in \code{\link{auc}}. With case weights,
#'   each pair counts as the product of its two weights. Rows with zero weight are
#'   ignored, so a class that only has zero weights counts as absent.
#'
#'   If \eqn{A_k} is the AUC for class \eqn{k} and \eqn{W_k} is the number of cases in
#'   the class, or their total weight, the prevalence average is
#'   \eqn{\sum_k W_k A_k / \sum_k W_k}. Changing \code{average} doesn't change the
#'   AUC of any class.
#' @section Formula:
#' \deqn{\mathrm{mAUC} = \sum_{k=1}^{K} w_k\,\mathrm{AUC}_k}{mAUC = sum(w * AUC)}
#'   \eqn{\mathrm{AUC}_k}{AUC[k]} is the \code{\link{auc}} with class \eqn{k} as the event and every
#'   other class as the non-event, using the scores in column \eqn{k}. The weights
#'   \eqn{w_k}{w} are \eqn{1/K} by default, or the share of each class in the data
#'   with \code{average = "prevalence"}.
#' @references D. J. Hand and R. J. Till (2001). A Simple Generalisation of the Area Under the ROC Curve
#'   for Multiple Class Classification Problems. Machine Learning 45, 171-186.
#'   \href{https://doi.org/10.1023/A:1010920819831}{10.1023/A:1010920819831}.
#'
#'   T. Fawcett (2006). An introduction to ROC analysis. Pattern Recognition Letters 27,
#'   861-874.
#'   \href{https://doi.org/10.1016/j.patrec.2005.10.010}{10.1016/j.patrec.2005.10.010}.
#' @seealso \code{\link{mlogLoss}}, \code{\link{auc}} and \code{\link{modelMetrics}}.
#' @examples
#' y <- c("a", "a", "b", "c")
#' p <- data.frame(c = 3:0, b = rep(1, 4), a = 3:0)
#' mauc(y, p)$auc  # a = 1, b = 0.5, c = 0
#' mauc(y, p[, c("a", "b", "c")])$mauc  # 0.5
#' mauc(y, p, average = "prevalence")$mauc  # (2 + 0.5 + 0) / 4 = 0.625
#'
#' # Columns are matched by name, whatever their order.
#' p <- cbind(b = c(.1, .7, .1), a = c(.8, .2, .2), c = c(.1, .1, .7))
#' mauc(c("a", "b", "c"), p)$mauc  # 1
#' @export
mauc <- function(actual, predicted, ..., classes = NULL, na_rm = FALSE,
                 weights = NULL, average = "macro") {
  .check_dots(...)
  .check_average(average)
  d <- .class_inputs(actual, predicted, classes, na_rm, FALSE, weights)
  areas <- .class_areas(d)
  auc <- areas$auc[1L, ]
  names(auc) <- d$classes
  if (anyNA(auc)) {
    reason <- if (!d$n_retained) "empty inputs" else if (!d$weight_sum) "zero_weight" else
      paste("one_class in", paste(d$classes[is.na(auc)], collapse = ", "))
    warning("Metric undefined for ", reason, call. = FALSE)
  }
  list(mauc = .mean_areas(areas, average), auc = auc)
}

.check_average <- function(average) {
  if (!identical(average, "macro") && !identical(average, "prevalence"))
    stop('average must be "macro" or "prevalence"')
}

# One-vs-rest areas, rows and weight, with a row per group and a column per
# class. Scores stay where they are. Only class codes and weights move.
.class_areas <- function(d, threads = 1L) {
  d <- .arrange(d, c("index", "weights"), index = TRUE)
  class_areas_(d$index, d$scores, d$columns, d$weights, d$ends, d$rows, threads)
}

.mean_areas <- function(areas, average) {
  vapply(seq_len(nrow(areas$auc)), function(g) {
    auc <- areas$auc[g, ]
    if (anyNA(auc)) return(NA_real_)
    if (average == "macro") return(mean(auc))
    # Scale first so even subnormal class weights can contribute to the mean.
    shares <- areas$weight[g, ] / max(areas$weight[g, ])
    sum(shares * auc) / sum(shares)
  }, numeric(1))
}

#' @title Confusion Matrix
#' @description Count the correct and incorrect predictions of each kind at a cutoff.
#'   With case weights, the cells hold the total weight instead.
#' @return A 2 by 2 matrix with predictions in rows and observed outcomes in columns.
#'   Non-events come first in both. The first row holds the true negatives and false
#'   negatives, and the second the false positives and true positives. With no data,
#'   all four cells are zero.
#'
#' @param actual Observed binary outcomes.
#' @param ... Not used. Options after this must be named.
#' @param event The label that counts as the event. Defaults to 1, TRUE or the
#'   second factor level. For text labels it is the second in sorted order, but
#'   you have to name the event if capitals or the locale could change that order.
#'   Also required for other numeric codes, such as 1 and 2.
#' @param na_rm If TRUE, drop rows with a missing value in any input. By default
#'   missing values cause an error.
#' @param predicted Scores or probabilities for the event, in the same order as
#'   \code{actual}.
#' @param cutoff A single number. Scores above it predict the event. By default a
#'   score equal to the cutoff predicts the non-event.
#' @param weights Optional case weights, one per row. They must be finite and not
#'   negative.
#' @param inclusive Set TRUE if a score equal to the cutoff should predict the event.
#' @param direction Use "higher" to predict the event above the cutoff, or "lower" to
#'   predict it below.
#' @param type Use "score" (the default) for any numeric scores. With "probability",
#'   predictions and cutoff must be between 0 and 1 and direction must be "higher".
#' @param use_names If \code{TRUE}, label the rows and columns of the matrix.
#'
#' @section Formula:
#' \tabular{lcc}{
#'     \tab Observed non-event \tab Observed event \cr
#'     Predicted non-event \tab TN \tab FN \cr
#'     Predicted event \tab FP \tab TP
#'   }
#'   By default a case is a predicted event if its score is above the cutoff. Each case
#'   adds one to a single cell, or its weight if there are case weights.
#' @references T. Fawcett (2006). An introduction to ROC analysis. Pattern Recognition Letters 27, 861-874.
#'   \href{https://doi.org/10.1016/j.patrec.2005.10.010}{10.1016/j.patrec.2005.10.010}.
#'
#'   G. A. Miller and P. E. Nicely (1955). An Analysis of Perceptual Confusions Among Some
#'   English Consonants. Journal of the Acoustical Society of America 27, 338-352.
#'   \href{https://doi.org/10.1121/1.1907526}{10.1121/1.1907526}.
#' @seealso \code{\link{recall}}, \code{\link{tnr}}, \code{\link{ppv}} and \code{\link{npv}}
#'   for rates from this table, \code{\link{threshold_diagnostics}} for others, and
#'   \code{\link{modelMetrics}} for many cutoffs at once.
#' @examples
#' data(altmanBland1994)
#' with(altmanBland1994, confusionMatrix(actual, predicted, use_names = TRUE))
#'
#' actual <- c(0, 0, 1)
#' predicted <- c(1, 0, 1)
#'
#' confusionMatrix(actual, predicted)
#'
#' confusionMatrix(actual, predicted, use_names = TRUE)
#' confusionMatrix(0:1, c(.5, .9))
#' confusionMatrix(0:1, c(.5, .9), inclusive = TRUE)
#'
#' @export

confusionMatrix <- function(actual, predicted, cutoff = .5, use_names = FALSE, ...,
                            event = NULL, na_rm = FALSE, weights = NULL,
                            inclusive = FALSE, direction = "higher", type = "score") {
  .check_dots(...)
  .decision("matrix", actual, predicted, cutoff, event, na_rm, weights,
            inclusive, direction, type, use_names = use_names)
}

#' @title Positive Predictive Value
#'
#' @description Of the cases predicted to be events, the share that were. Also called
#'   precision. TP / (TP + FP).
#'
#' @aliases precision
#'
#' @inheritParams confusionMatrix
#' @return One number. If the denominator is zero, the result is NA with a warning.
#'
#' @section Formula:
#' \deqn{\mathrm{PPV} = \frac{\mathrm{TP}}{\mathrm{TP} + \mathrm{FP}}}{PPV = TP / (TP + FP)}
#'   TP, FP, FN and TN are the four cells of the \code{\link{confusionMatrix}}, or
#'   their total weights. The result depends on how common the event is, so it does
#'   not carry over to a population with another event rate.
#' @references D. G. Altman and J. M. Bland (1994). Diagnostic tests 2. Predictive values. BMJ 309, 102.
#'   \href{https://doi.org/10.1136/bmj.309.6947.102}{10.1136/bmj.309.6947.102}.
#'
#'   C. D. Manning, P. Raghavan and H. Schuetze (2008). Evaluation in information retrieval.
#'   Introduction to Information Retrieval, chapter 8.
#'   \href{https://nlp.stanford.edu/IR-book/pdf/08eval.pdf}{nlp.stanford.edu}.
#' @seealso \code{\link{recall}}, \code{\link{npv}}, \code{\link{fScore}} and \code{\link{confusionMatrix}}.
#' @examples
#' y <- rep(1:0, each = 4)
#' p <- c(.9, .7, .4, .2, .8, .3, .2, .1)  # TP 2, FN 2, FP 1, TN 3
#' ppv(y, p)  # 2/3
#' precision(y, p, cutoff = .95)  # NA with a warning, nothing is predicted
#'
#' @export

ppv <- function(actual, predicted, cutoff = .5, ...,
                event = NULL, na_rm = FALSE, weights = NULL,
                inclusive = FALSE, direction = "higher", type = "score") {
  .check_dots(...)
  .decision("precision", actual, predicted, cutoff, event, na_rm, weights,
            inclusive, direction, type)
}

#' @export

precision <- ppv

#' @title Negative Predictive Value
#'
#' @description Of the cases predicted to be non-events, the share that were.
#'   TN / (TN + FN).
#'
#' @inheritParams confusionMatrix
#' @return One number. If the denominator is zero, the result is NA with a warning.
#'
#' @section Formula:
#' \deqn{\mathrm{NPV} = \frac{\mathrm{TN}}{\mathrm{TN} + \mathrm{FN}}}{NPV = TN / (TN + FN)}
#'   TP, FP, FN and TN are the four cells of the \code{\link{confusionMatrix}}, or
#'   their total weights. The result depends on how common the event is. For a rare
#'   event it is high even if the scores are random.
#' @references D. G. Altman and J. M. Bland (1994). Diagnostic tests 2. Predictive values. BMJ 309, 102.
#'   \href{https://doi.org/10.1136/bmj.309.6947.102}{10.1136/bmj.309.6947.102}.
#'
#'   D. G. Altman and J. M. Bland (1994). Diagnostic tests 1. Sensitivity and specificity. BMJ
#'   308, 1552. \href{https://doi.org/10.1136/bmj.308.6943.1552}{10.1136/bmj.308.6943.1552}.
#' @seealso \code{\link{ppv}}, \code{\link{tnr}} and \code{\link{confusionMatrix}}.
#' @examples
#' y <- rep(1:0, each = 4)
#' p <- c(.9, .7, .4, .2, .8, .3, .2, .1)  # TP 2, FN 2, FP 1, TN 3
#' npv(y, p)  # 3/5
#'
#' @export

npv <- function(actual, predicted, cutoff = .5, ...,
                event = NULL, na_rm = FALSE, weights = NULL,
                inclusive = FALSE, direction = "higher", type = "score") {
  .check_dots(...)
  .decision("npv", actual, predicted, cutoff, event, na_rm, weights,
            inclusive, direction, type)
}

#' @title Recall, Sensitivity, True Positive Rate
#'
#' @aliases sensitivity tpr
#'
#' @description Of the events, the share that were predicted. The three names are the
#'   same function. TP / (TP + FN).
#'
#' @inheritParams confusionMatrix
#' @return One number. If the denominator is zero, the result is NA with a warning.
#'
#' @section Formula:
#' \deqn{\mathrm{Recall} = \frac{\mathrm{TP}}{\mathrm{TP} + \mathrm{FN}}}{Recall = TP / (TP + FN)}
#'   TP, FP, FN and TN are the four cells of the \code{\link{confusionMatrix}}, or
#'   their total weights.
#' @references D. G. Altman and J. M. Bland (1994). Diagnostic tests 1. Sensitivity and specificity. BMJ
#'   308, 1552. \href{https://doi.org/10.1136/bmj.308.6943.1552}{10.1136/bmj.308.6943.1552}.
#'
#'   C. D. Manning, P. Raghavan and H. Schuetze (2008). Evaluation in information retrieval.
#'   Introduction to Information Retrieval, chapter 8.
#'   \href{https://nlp.stanford.edu/IR-book/pdf/08eval.pdf}{nlp.stanford.edu}.
#' @seealso \code{\link{ppv}}, \code{\link{tnr}}, \code{\link{threshold_diagnostics}} and \code{\link{confusionMatrix}}.
#' @examples
#' y <- rep(1:0, each = 4)
#' p <- c(.9, .7, .4, .2, .8, .3, .2, .1)  # TP 2, FN 2, FP 1, TN 3
#' recall(y, p)  # 2/4
#' recall(y, p, cutoff = .4)  # 2/4, a score equal to the cutoff is not flagged
#' recall(y, p, cutoff = .4, inclusive = TRUE)  # 3/4
#'
#' @export

recall <- function(actual, predicted, cutoff = .5, ...,
                   event = NULL, na_rm = FALSE, weights = NULL,
                   inclusive = FALSE, direction = "higher", type = "score") {
  .check_dots(...)
  .decision("sensitivity", actual, predicted, cutoff, event, na_rm, weights,
            inclusive, direction, type)
}

#' @export
sensitivity <- recall

#' @export
tpr <- recall

#' @title Specificity, True Negative Rate
#'
#' @aliases specificity tnr
#'
#' @description Of the non-events, the share that were predicted to be non-events. The
#'   two names are the same function. TN / (TN + FP).
#'
#' @inheritParams confusionMatrix
#' @return One number. If the denominator is zero, the result is NA with a warning.
#'
#' @section Formula:
#' \deqn{\mathrm{Specificity} = \frac{\mathrm{TN}}{\mathrm{TN} + \mathrm{FP}}}{Specificity = TN / (TN + FP)}
#'   TP, FP, FN and TN are the four cells of the \code{\link{confusionMatrix}}, or
#'   their total weights.
#' @references D. G. Altman and J. M. Bland (1994). Diagnostic tests 1. Sensitivity and specificity. BMJ
#'   308, 1552. \href{https://doi.org/10.1136/bmj.308.6943.1552}{10.1136/bmj.308.6943.1552}.
#'
#'   T. Fawcett (2006). An introduction to ROC analysis. Pattern Recognition Letters 27,
#'   861-874.
#'   \href{https://doi.org/10.1016/j.patrec.2005.10.010}{10.1016/j.patrec.2005.10.010}.
#' @seealso \code{\link{recall}}, \code{\link{npv}}, \code{\link{threshold_diagnostics}} and \code{\link{confusionMatrix}}.
#' @examples
#' y <- rep(1:0, each = 4)
#' p <- c(.9, .7, .4, .2, .8, .3, .2, .1)  # TP 2, FN 2, FP 1, TN 3
#' tnr(y, p)  # 3/4
#'
#' @export

tnr <- function(actual, predicted, cutoff = .5, ...,
                event = NULL, na_rm = FALSE, weights = NULL,
                inclusive = FALSE, direction = "higher", type = "score") {
  .check_dots(...)
  .decision("specificity", actual, predicted, cutoff, event, na_rm, weights,
            inclusive, direction, type)
}

#' @export
specificity <- tnr

#' @title F1 Score
#' @description The harmonic mean of precision and recall, 2TP / (2TP + FP + FN).
#'
#' @inheritParams confusionMatrix
#' @return One number. If the denominator is zero, the result is NA with a warning.
#'
#' @section Formula:
#' \deqn{F_1 = \frac{2 P R}{P + R} = \frac{2\,\mathrm{TP}}{2\,\mathrm{TP} + \mathrm{FP} + \mathrm{FN}}}{F1 = 2 P R / (P + R) = 2 TP / (2 TP + FP + FN)}
#'   TP, FP, FN and TN are the four cells of the \code{\link{confusionMatrix}}, or
#'   their total weights. \eqn{P} is the precision and \eqn{R} the recall. True
#'   negatives play no part.
#' @references L. R. Dice (1945). Measures of the Amount of Ecologic Association Between Species. Ecology
#'   26, 297-302. \href{https://doi.org/10.2307/1932409}{10.2307/1932409}.
#'
#'   C. J. van Rijsbergen (1974). Foundation of evaluation. Journal of Documentation 30,
#'   365-373. \href{https://doi.org/10.1108/eb026584}{10.1108/eb026584}.
#'
#'   C. D. Manning, P. Raghavan and H. Schuetze (2008). Evaluation in information retrieval.
#'   Introduction to Information Retrieval, chapter 8.
#'   \href{https://nlp.stanford.edu/IR-book/pdf/08eval.pdf}{nlp.stanford.edu}.
#' @seealso \code{\link{fScore}}, \code{\link{ppv}}, \code{\link{recall}} and \code{\link{mcc}}.
#' @examples
#' y <- rep(1:0, each = 4)
#' p <- c(.9, .7, .4, .2, .8, .3, .2, .1)  # TP 2, FN 2, FP 1, TN 3
#' f1Score(y, p)  # 4/7
#' f1Score(y, p, cutoff = .95)  # 0, all four events are missed
#'
#' @export

f1Score <- function(actual, predicted, cutoff = .5, ...,
                    event = NULL, na_rm = FALSE, weights = NULL,
                    inclusive = FALSE, direction = "higher", type = "score") {
  .check_dots(...)
  .decision("f1", actual, predicted, cutoff, event, na_rm, weights,
            inclusive, direction, type)
}

#' @title F Score
#' @description A weighted harmonic mean of precision and recall. \code{beta} sets the
#'   balance between them. A beta of 1 gives the \code{\link{f1Score}}.
#'
#' @inheritParams confusionMatrix
#' @return One number. If the denominator is zero, the result is NA with a warning.
#' @param beta A positive number. Values above 1 favor recall, and values below 1
#'   favor precision.
#'
#' @section Formula:
#' \deqn{F_\beta = \frac{(1 + \beta^2)\,\mathrm{TP}}{(1 + \beta^2)\,\mathrm{TP} + \beta^2\,\mathrm{FN} + \mathrm{FP}}}{F = (1 + beta^2) TP / ((1 + beta^2) TP + beta^2 FN + FP)}
#'   TP, FP, FN and TN are the four cells of the \code{\link{confusionMatrix}}, or
#'   their total weights.
#' @references C. J. van Rijsbergen (1974). Foundation of evaluation. Journal of Documentation 30, 365-373.
#'   \href{https://doi.org/10.1108/eb026584}{10.1108/eb026584}.
#'
#'   C. D. Manning, P. Raghavan and H. Schuetze (2008). Evaluation in information retrieval.
#'   Introduction to Information Retrieval, chapter 8.
#'   \href{https://nlp.stanford.edu/IR-book/pdf/08eval.pdf}{nlp.stanford.edu}.
#' @seealso \code{\link{f1Score}}, \code{\link{ppv}} and \code{\link{recall}}.
#' @examples
#' y <- rep(1:0, each = 4)
#' p <- c(.9, .7, .4, .2, .8, .3, .2, .1)  # TP 2, FN 2, FP 1, TN 3
#' fScore(y, p, beta = 2)   # 10/19, closer to the recall of 1/2
#' fScore(y, p, beta = .5)  # 5/8, closer to the precision of 2/3
#'
#' @export

fScore <- function(actual, predicted, cutoff = .5, beta = 1, ...,
                   event = NULL, na_rm = FALSE, weights = NULL,
                   inclusive = FALSE, direction = "higher", type = "score") {
  .check_dots(...)
  .decision("f1", actual, predicted, cutoff, event, na_rm, weights,
            inclusive, direction, type, beta = beta)
}

#' @title Matthews Correlation Coefficient
#' @description The correlation between the observed and predicted classes, from -1
#'   to 1. Perfect predictions give 1.
#'
#' @inheritParams confusionMatrix
#' @return One number. If the denominator is zero, the result is NA with a warning.
#'
#' @section Formula:
#' \deqn{\mathrm{MCC} = \frac{\mathrm{TP}\,\mathrm{TN} - \mathrm{FP}\,\mathrm{FN}}{\sqrt{(\mathrm{TP}+\mathrm{FP})(\mathrm{TP}+\mathrm{FN})(\mathrm{TN}+\mathrm{FP})(\mathrm{TN}+\mathrm{FN})}}}{MCC = (TP TN - FP FN) / sqrt((TP + FP) (TP + FN) (TN + FP) (TN + FN))}
#'   TP, FP, FN and TN are the four cells of the \code{\link{confusionMatrix}}, or
#'   their total weights. The cutoff has no default.
#' @references B. W. Matthews (1975). Comparison of the predicted and observed secondary structure of T4
#'   phage lysozyme. Biochimica et Biophysica Acta 405, 442-451.
#'   \href{https://doi.org/10.1016/0005-2795(75)90109-9}{10.1016/0005-2795(75)90109-9}.
#'
#'   D. Chicco and G. Jurman (2020). The advantages of the Matthews correlation coefficient
#'   (MCC) over F1 score and accuracy in binary classification evaluation. BMC Genomics 21,
#'   article 6. \href{https://doi.org/10.1186/s12864-019-6413-7}{10.1186/s12864-019-6413-7}.
#' @seealso \code{\link{kappa}}, \code{\link{f1Score}} and \code{\link{confusionMatrix}}.
#' @examples
#' y <- rep(1:0, each = 4)
#' p <- c(.9, .7, .4, .2, .8, .3, .2, .1)  # TP 2, FN 2, FP 1, TN 3
#' mcc(y, p, .5)  # 4 / sqrt(240) = 0.258
#' data(chiccoJurman2020)
#' with(subset(chiccoJurman2020, scenario == "A1"), mcc(actual, predicted, 0.5))
#'
#' @export

mcc <- function(actual, predicted, cutoff, ...,
                event = NULL, na_rm = FALSE, weights = NULL,
                inclusive = FALSE, direction = "higher", type = "score") {
  .check_dots(...)
  .decision("mcc", actual, predicted, cutoff, event, na_rm, weights,
            inclusive, direction, type)
}

#' @title Cohen's Kappa
#'
#' @description Agreement between the observed and predicted classes, compared with
#'   the agreement expected by chance. Perfect agreement gives 1 and chance-level
#'   agreement gives 0.
#'
#' @inheritParams confusionMatrix
#' @return One number. If the denominator is zero, the result is NA with a warning.
#'
#' @section Formula:
#' \deqn{\kappa = \frac{p_o - p_e}{1 - p_e}}{kappa = (po - pe) / (1 - pe)}
#'   \eqn{p_o}{po} is the share of cases on which the predicted and observed classes
#'   agree. \eqn{p_e}{pe} is the share expected by chance, \eqn{uv + (1 - u)(1 - v)},
#'   where \eqn{u} is the share predicted to be events and \eqn{v} the share that were.
#'
#'   Base R also has a \code{\link[base]{kappa}}, for condition numbers. Write
#'   \code{ModelMetrics::kappa()} if the package is not attached.
#' @references J. Cohen (1960). A Coefficient of Agreement for Nominal Scales. Educational and
#'   Psychological Measurement 20, 37-46.
#'   \href{https://doi.org/10.1177/001316446002000104}{10.1177/001316446002000104}.
#' @seealso \code{\link{mcc}}, \code{\link{threshold_diagnostics}} and \code{\link{confusionMatrix}}.
#' @examples
#' y <- rep(1:0, each = 4)
#' p <- c(.9, .7, .4, .2, .8, .3, .2, .1)  # TP 2, FN 2, FP 1, TN 3
#' kappa(y, p)  # (5/8 - 1/2) / (1 - 1/2) = 0.25
#'
#' @export

kappa <- function(actual, predicted, cutoff = .5, ...,
                  event = NULL, na_rm = FALSE, weights = NULL,
                  inclusive = FALSE, direction = "higher", type = "score") {
  .check_dots(...)
  .decision("kappa", actual, predicted, cutoff, event, na_rm, weights,
            inclusive, direction, type)
}
