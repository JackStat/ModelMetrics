#' Ten rain forecasts from Brier (1950)
#'
#' Table 1 gives a probability for rain and its complement on each occasion.
#' Three forecasts verified as rain. The original score sums errors for both
#' categories. For binary outcomes this gives twice \code{\link{brier}()}.
#'
#' @format A data frame with 10 rows in publication order and 3 columns.
#' \describe{
#'   \item{occasion}{Forecast number from 1 through 10.}
#'   \item{rain}{Observed outcome, 1 for rain and 0 for no rain.}
#'   \item{probability}{Forecast probability of rain, between 0 and 1.}
#' }
#' @source G. W. Brier (1950). Verification of forecasts expressed in terms
#'   of probability. Monthly Weather Review 78, 1-3, Table 1 and equation 2.
#'   \url{https://journals.ametsoc.org/view/journals/mwre/78/1/1520-0493_1950_078_0001_vofeit_2_0_co_2.xml}
#' @examples
#' data(brier1950)
#' with(brier1950, brier(rain, probability))     # 0.095
#' with(brier1950, 2 * brier(rain, probability)) # 0.19
"brier1950"

#' Six stop consonants from Miller and Nicely (1955)
#'
#' Table XVIII reports 2,000 responses in a channel spanning 200 to 6,500 Hz
#' at a signal-to-noise ratio of -12 dB. The articulation score is the
#' fraction correctly heard. Use the same numeric encoding for both factors
#' when calculating the complementary error with \code{\link{ce}()}.
#'
#' @format A data frame with 36 cells and 3 columns.
#' \describe{
#'   \item{spoken}{Consonant presented, a factor with levels p, t, k, b, d, g.}
#'   \item{heard}{Listener response, a factor with the same levels.}
#'   \item{count}{Number of responses for this combination.}
#' }
#' @source G. A. Miller and P. E. Nicely (1955). An analysis of perceptual
#'   confusions among some English consonants. Journal of the Acoustical
#'   Society of America 27, 338-352, Table XVIII, p. 346.
#'   \href{https://doi.org/10.1121/1.1907526}{10.1121/1.1907526}
#' @examples
#' data(millerNicely1955)
#' with(millerNicely1955, 1 - ce(rep(as.integer(spoken), count),
#'                              rep(as.integer(heard), count)))
"millerNicely1955"

#' Survival times from Box and Cox (1964)
#'
#' Four observations in each of 12 combinations of poison and treatment.
#' Table 2 at power 1 gives the residual sum of squares for an additive fit
#' on the original scale. Multiply \code{\link{mse}()} by the sample size
#' to recover that quantity. This is an in-sample calculation.
#'
#' @format A data frame with 48 rows and 3 columns.
#' \describe{
#'   \item{poison}{Poison group, a factor with levels I, II, III.}
#'   \item{treatment}{Treatment group, a factor with levels A through D.}
#'   \item{time}{Survival time in units of 10 hours, before transformation.}
#' }
#' @source G. E. P. Box and D. R. Cox (1964). An analysis of transformations.
#'   Journal of the Royal Statistical Society, Series B 26, Tables 1 and 2,
#'   pp. 220-221. \href{https://doi.org/10.1111/j.2517-6161.1964.tb00553.x}{10.1111/j.2517-6161.1964.tb00553.x}
#' @examples
#' data(boxCox1964)
#' fit <- stats::lm(time ~ poison + treatment, data = boxCox1964)
#' nrow(boxCox1964) * mse(boxCox1964$time, stats::fitted(fit))
"boxCox1964"

#' CT image ratings from Hanley and McNeil (1982)
#'
#' The counts in Table I expand to 58 normal and 51 abnormal images.
#' Rows are grouped by status and rating. Original reading order and
#' identifiers are unavailable. The empirical \code{\link{auc}()} gives
#' half credit for tied pairs and rounds to 0.893 as in Table II.
#'
#' @format A data frame with 109 rows and 2 columns.
#' \describe{
#'   \item{abnormal}{Reference status, 0 for normal and 1 for abnormal.}
#'   \item{rating}{Ordinal reader score from 1 (definitely normal) through
#'   3 (questionable) to 5 (definitely abnormal). Higher scores favor the event.}
#' }
#' @source J. A. Hanley and B. J. McNeil (1982). The meaning and use of the
#'   area under a receiver operating characteristic (ROC) curve.
#'   Radiology 143, 29-36, Tables I and II. \href{https://doi.org/10.1148/radiology.143.1.7063747}{10.1148/radiology.143.1.7063747}
#' @examples
#' data(hanleyMcNeil1982)
#' with(hanleyMcNeil1982, table(abnormal, rating))
#' with(hanleyMcNeil1982, auc(abnormal, rating))
"hanleyMcNeil1982"

#' Liver scans from Altman and Bland (1994)
#'
#' Expanded counts for 344 scans, with 231 true positives, 32 false
#' positives, 27 false negatives and 54 true negatives. The ordering is
#' constructed from the table. Use the two binary columns as decisions.
#'
#' @format A data frame with 344 rows and 2 columns.
#' \describe{
#'   \item{actual}{Pathology result, 1 for abnormal and 0 for normal.}
#'   \item{predicted}{Liver scan result with the same coding.}
#' }
#' @source D. G. Altman and J. M. Bland (1994). Diagnostic tests 1.
#'   Sensitivity and specificity. BMJ 308, 1552. \href{https://doi.org/10.1136/bmj.308.6943.1552}{10.1136/bmj.308.6943.1552}
#'   See also Diagnostic tests 2. Predictive values. BMJ 309, 102.
#'   \href{https://doi.org/10.1136/bmj.309.6947.102}{10.1136/bmj.309.6947.102}
#' @examples
#' data(altmanBland1994)
#' with(altmanBland1994, confusionMatrix(actual, predicted))
#' with(altmanBland1994, c(sensitivity(actual, predicted), specificity(actual, predicted),
#'                         ppv(actual, predicted), npv(actual, predicted)))
"altmanBland1994"

#' First-horizon forecasts from the M3 competition (2000)
#'
#' Each row pairs the first held-out value with two original submissions.
#' Each series has its own scale and frequency. To reproduce the first
#' horizon of Table 6, divide both values by their pairwise mean before
#' computing \code{\link{mae}()} and multiply by 100. All values are positive.
#'
#' @format A data frame with 3,003 rows and 4 columns.
#' \describe{
#'   \item{series}{Series identifier in the Mcomp archive.}
#'   \item{actual}{First held-out observation in the series' units.}
#'   \item{naive2}{First Naive2 forecast in the same units.}
#'   \item{theta}{First Theta forecast in the same units.}
#' }
#' @source S. Makridakis and M. Hibon (2000). The M3-Competition.
#'   International Journal of Forecasting 16, 451-476, Appendix B, Table 6.
#'   \href{https://doi.org/10.1016/S0169-2070(00)00057-1}{10.1016/S0169-2070(00)00057-1}
#'   Extracted by series identifier from M3 and M3Forecast in Mcomp 2.8,
#'   R. Hyndman and contributors (GPL-3). \url{https://pkg.robjhyndman.com/Mcomp/}
#' @examples
#' data(m3First2000)
#' with(m3First2000, {
#'   scale <- (actual + theta) / 2
#'   100 * mae(actual / scale, theta / scale)
#' })
"m3First2000"

#' Scored examples from Fawcett (2006)
#'
#' The illustrative ROC curve in Figure 3 has ten positives and ten negatives.
#' The paper includes the instance at the labeled threshold. A cutoff halfway
#' between adjacent scores reproduces that decision with a strict comparison.
#'
#' @format A data frame with 20 rows and 3 columns.
#' \describe{
#'   \item{instance}{Example number in descending score order.}
#'   \item{actual}{1 for a positive and 0 for a negative.}
#'   \item{score}{Classifier score. Higher scores indicate stronger evidence for 1.}
#' }
#' @source T. Fawcett (2006). An introduction to ROC analysis.
#'   Pattern Recognition Letters 27, 861-874, Figure 3.
#'   \href{https://doi.org/10.1016/j.patrec.2005.10.010}{10.1016/j.patrec.2005.10.010}
#' @examples
#' data(fawcett2006)
#' with(fawcett2006, auc(actual, score))
#' with(fawcett2006, confusionMatrix(actual, score, cutoff = 0.535))
"fawcett2006"

#' Public stroke outcome scores from Robin and colleagues (2011)
#'
#' Marginal counts by marker for the 113 observations in the public aSAH
#' data. Each marker describes the same 72 good and 41 poor outcomes.
#' Use one marker at a time. The counts do not preserve pairing across
#' markers. The paper describes 141 patients and focuses on partial area.
#' Full empirical AUCs here describe only the distributed subset.
#'
#' @format A data frame with 55 rows and 4 columns.
#' \describe{
#'   \item{marker}{Either wfns (neurological grade) or s100b (biomarker).}
#'   \item{score}{Observed WFNS grade or S100B value on the source scale.}
#'   \item{good}{Count with good six-month outcome at this score.}
#'   \item{poor}{Count with poor six-month outcome at this score, the event.}
#' }
#' @source X. Robin et al. (2011). pROC. BMC Bioinformatics 12, 77, Figure 1.
#'   \href{https://doi.org/10.1186/1471-2105-12-77}{10.1186/1471-2105-12-77} Aggregated from aSAH in pROC 1.19.0.1
#'   (GPL-3 or later), originally from N. Turck et al. (2010).
#'   \href{https://doi.org/10.1007/s00134-009-1641-y}{10.1007/s00134-009-1641-y}
#' @examples
#' data(robin2011)
#' with(subset(robin2011, marker == "wfns"), {
#'   y <- rep(0:1, c(sum(good), sum(poor)))
#'   auc(y, c(rep(score, good), rep(score, poor)))
#' })
"robin2011"

#' Six classification scenarios from Chicco and Jurman (2020)
#'
#' Each scenario expands one confusion matrix from Table 4 into 100
#' binary decisions, ordered by cell. Evaluate each scenario separately.
#' Pooling them changes the class balance and the question being asked.
#'
#' @format A data frame with 600 rows and 3 columns.
#' \describe{
#'   \item{scenario}{A1, A2, B1, B2, C1 or C2. A has a positive majority,
#'   B is balanced and C has a negative majority.}
#'   \item{actual}{Observed class, 1 for positive and 0 for negative.}
#'   \item{predicted}{Predicted class with the same coding.}
#' }
#' @source D. Chicco and G. Jurman (2020). The advantages of the Matthews
#'   correlation coefficient (MCC) over F1 score and accuracy in binary
#'   classification evaluation. BMC Genomics 21, 6, Table 4.
#'   \href{https://doi.org/10.1186/s12864-019-6413-7}{10.1186/s12864-019-6413-7}
#' @examples
#' data(chiccoJurman2020)
#' with(subset(chiccoJurman2020, scenario == "A1"),
#'      c(accuracy = 1 - ce(actual, predicted), F1 = f1Score(actual, predicted),
#'        MCC = mcc(actual, predicted, 0.5)))
"chiccoJurman2020"
