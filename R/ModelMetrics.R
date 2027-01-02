#' @useDynLib ModelMetrics
#' @importFrom Rcpp sourceCpp
NULL

#' Test data
#'
#' @name testDF
#' @docType data
NULL


#' @title Multiclass Log Loss
#'
#' @description Mean negative log probability of the observed class.
#'
#' @param actual A vector of the labels. Can be \code{numeric, character, or factor}
#' @param ... Reserved. Supply options by name.
#' @param classes Class order. Required for unnamed matrices. Named columns match by label.
#'   Defaults to factor levels or sorted observed labels.
#' @param na_rm If TRUE, omit rows missing any required input in vector or matrix calls.
#'   The default raises an error on missing values.
#' @param predicted Numeric probability matrix or data frame with rows summing to one within 1e-12.
#'
#' @export

mlogLoss <- function(actual, predicted, ..., classes = NULL, na_rm = FALSE) {
  .check_dots(...)
  d <- .class_inputs(actual, predicted, classes, na_rm, TRUE)
  if (!length(d$actual)) {
    warning("Metric undefined for empty inputs", call. = FALSE)
    return(NA_real_)
  }
  eps <- 1e-15
  mlogLoss_(d$actual, pmax(pmin(d$predicted, 1 - eps), eps))
}


#' @title Multiclass Area Under the Curve
#'
#' @description One-vs-rest AUC for each class and the macro mean.
#'
#' @param actual A vector of the labels. Can be \code{numeric, character, or factor}
#' @param ... Reserved. Supply options by name.
#' @param classes Class order. Required for unnamed matrices. Named columns match by label.
#'   Defaults to factor levels or sorted observed labels.
#' @param na_rm If TRUE, omit rows missing any required input in vector or matrix calls.
#'   The default raises an error on missing values.
#' @param predicted Numeric matrix or data frame of finite class scores.
#'
#'
#' @examples
#' setosa <- glm(I(Species == 'setosa') ~ Sepal.Length, data = iris, family = 'binomial')
#' versicolor <- glm(I(Species == 'versicolor') ~ Sepal.Length, data = iris, family = 'binomial')
#' virginica <- glm(I(Species == 'virginica') ~ Sepal.Length, data = iris, family = 'binomial')
#'
#' Pred <-
#'   data.frame(
#'     setosa = predict(setosa, type = 'response')
#'     ,versicolor = predict(versicolor, type = 'response')
#'     ,virginica = predict(virginica, type = 'response')
#'   )
#'
#' Predicted = Pred/rowSums(Pred)
#' Actual = iris$Species
#'
#' mauc(Actual, Predicted)
#'
#' @export

mauc <- function(actual, predicted, ..., classes = NULL, na_rm = FALSE) {
  .check_dots(...)
  d <- .class_inputs(actual, predicted, classes, na_rm, FALSE)
  values <- vapply(seq_len(ncol(d$predicted)), function(j) {
    y <- d$actual == j
    if (!any(y) || all(y)) return(NA_real_)
    x <- d$predicted[, j]
    auc3_(y, x, frankv(unname(x)))
  }, numeric(1))
  if (anyNA(values))
    warning("Metric undefined for ", if (length(d$actual)) "one_class" else "empty inputs",
            call. = FALSE)
  list(mauc = mean(values), auc = values)
}


#' @title Confusion Matrix
#' @description Create a confusion matrix given a specific cutoff.
#'
#' @param actual A vector of the labels
#' @param ... Reserved. Supply options by name.
#' @param event Binary event label for vector inputs. Defaults to 1, TRUE or the second
#'   factor level. Character labels use factor order. Other numeric codes require an event.
#' @param na_rm If TRUE, omit rows missing any required input in vector or matrix calls.
#'   The default raises an error on missing values.
#' @param predicted A vector of predicted values
#' @param cutoff A cutoff for the predicted values
#' @param use_names If \code{TRUE}, the dimnames of the output matrix will be labelled to indicate
#'   which axes show the actual and predicted classes.
#'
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
#'
#' @export

confusionMatrix <- function(actual, predicted, cutoff = .5, use_names = FALSE, ..., event = NULL, na_rm = FALSE) {
  .check_dots(...)
  d <- .decision_inputs(actual, predicted, cutoff, event, na_rm)
  if (!.flag(use_names)) stop("use_names must be logical")
  confusionMatrix_(d$actual, d$predicted, cutoff, use_names)
}



#' @title Positive Predictive Value
#'
#' @description True Positives / (True Positives + False Positives)
#'
#' @aliases precision
#'
#' @param actual A vector of the labels
#' @param ... Reserved. Supply options by name.
#' @param event Binary event label for vector inputs. Defaults to 1, TRUE or the second
#'   factor level. Character labels use factor order. Other numeric codes require an event.
#' @param na_rm If TRUE, omit rows missing any required input in vector or matrix calls.
#'   The default raises an error on missing values.
#' @param predicted A vector of predicted values
#' @param cutoff A cutoff for the predicted values
#'
#' @examples
#' data(testDF)
#' glmModel <- glm(y ~ ., data = testDF, family="binomial")
#' Preds <- predict(glmModel, type = 'response')
#'
#' ppv(testDF$y, Preds, cutoff = 0)
#' precision(testDF$y, Preds, cutoff = 0)
#'
#' @export

ppv <- function(actual, predicted, cutoff = .5, ..., event = NULL, na_rm = FALSE) {
  .check_dots(...)
  d <- .decision_inputs(actual, predicted, cutoff, event, na_rm)
  ppv_(d$actual, d$predicted, cutoff)
}

#' @export

precision <- function(actual, predicted, cutoff = .5, ..., event = NULL, na_rm = FALSE) {
  .check_dots(...)
  d <- .decision_inputs(actual, predicted, cutoff, event, na_rm)
  ppv_(d$actual, d$predicted, cutoff)
}




#' @title Negative Predictive Value
#'
#' @description True Negatives / (True Negatives + False Negatives)
#'
#' @param actual A vector of the labels
#' @param ... Reserved. Supply options by name.
#' @param event Binary event label for vector inputs. Defaults to 1, TRUE or the second
#'   factor level. Character labels use factor order. Other numeric codes require an event.
#' @param na_rm If TRUE, omit rows missing any required input in vector or matrix calls.
#'   The default raises an error on missing values.
#' @param predicted A vector of predicted values
#' @param cutoff A cutoff for the predicted values
#'
#' @examples
#' data(testDF)
#' glmModel <- glm(y ~ ., data = testDF, family="binomial")
#' Preds <- predict(glmModel, type = 'response')
#'
#' npv(testDF$y, Preds, cutoff = 0)
#'
#' @export

npv <- function(actual, predicted, cutoff = .5, ..., event = NULL, na_rm = FALSE) {
  .check_dots(...)
  d <- .decision_inputs(actual, predicted, cutoff, event, na_rm)
  npv_(d$actual, d$predicted, cutoff)
}



#' @title Recall, Sensitivity, tpr
#'
#' @aliases sensitivity tpr
#'
#' @description True Positives / (True Positives + False Negatives)
#'
#' @param actual A vector of the labels
#' @param ... Reserved. Supply options by name.
#' @param event Binary event label for vector inputs. Defaults to 1, TRUE or the second
#'   factor level. Character labels use factor order. Other numeric codes require an event.
#' @param na_rm If TRUE, omit rows missing any required input in vector or matrix calls.
#'   The default raises an error on missing values.
#' @param predicted A vector of predicted values
#' @param cutoff A cutoff for the predicted values
#'
#' @examples
#' data(testDF)
#' glmModel <- glm(y ~ ., data = testDF, family="binomial")
#' Preds <- predict(glmModel, type = 'response')
#'
#' recall(testDF$y, Preds, cutoff = 0)
#' sensitivity(testDF$y, Preds, cutoff = 0)
#' tpr(testDF$y, Preds, cutoff = 0)
#'
#' @export

recall <- function(actual, predicted, cutoff = .5, ..., event = NULL, na_rm = FALSE) {
  .check_dots(...)
  d <- .decision_inputs(actual, predicted, cutoff, event, na_rm)
  recall_(d$actual, d$predicted, cutoff)
}

#' @export
sensitivity <- function(actual, predicted, cutoff = .5, ..., event = NULL, na_rm = FALSE) {
  .check_dots(...)
  d <- .decision_inputs(actual, predicted, cutoff, event, na_rm)
  recall_(d$actual, d$predicted, cutoff)
}

#' @export
tpr <- function(actual, predicted, cutoff = .5, ..., event = NULL, na_rm = FALSE) {
  .check_dots(...)
  d <- .decision_inputs(actual, predicted, cutoff, event, na_rm)
  recall_(d$actual, d$predicted, cutoff)
}


#' @title Specificity, True negative rate
#'
#' @aliases specificity tnr
#'
#' @description True Negatives / (True Negatives + False Positives)
#'
#' @param actual A vector of the labels
#' @param ... Reserved. Supply options by name.
#' @param event Binary event label for vector inputs. Defaults to 1, TRUE or the second
#'   factor level. Character labels use factor order. Other numeric codes require an event.
#' @param na_rm If TRUE, omit rows missing any required input in vector or matrix calls.
#'   The default raises an error on missing values.
#' @param predicted A vector of predicted values
#' @param cutoff A cutoff for the predicted values
#'
#' @examples
#' data(testDF)
#' glmModel <- glm(y ~ ., data = testDF, family="binomial")
#' Preds <- predict(glmModel, type = 'response')
#'
#' tnr(testDF$y, Preds, cutoff = 0)
#' specificity(testDF$y, Preds, cutoff = 0)
#'
#' @export

tnr <- function(actual, predicted, cutoff = .5, ..., event = NULL, na_rm = FALSE) {
  .check_dots(...)
  d <- .decision_inputs(actual, predicted, cutoff, event, na_rm)
  tnr_(d$actual, d$predicted, cutoff)
}

#' @export
specificity <- function(actual, predicted, cutoff = .5, ..., event = NULL, na_rm = FALSE) {
  .check_dots(...)
  d <- .decision_inputs(actual, predicted, cutoff, event, na_rm)
  tnr_(d$actual, d$predicted, cutoff)
}


#' @title F1 Score
#' @description Calculates the f1 score
#'
#' @param actual A vector of the labels
#' @param ... Reserved. Supply options by name.
#' @param event Binary event label for vector inputs. Defaults to 1, TRUE or the second
#'   factor level. Character labels use factor order. Other numeric codes require an event.
#' @param na_rm If TRUE, omit rows missing any required input in vector or matrix calls.
#'   The default raises an error on missing values.
#' @param predicted A vector of predicted values
#' @param cutoff A cutoff for the predicted values
#'
#' @export

f1Score <- function(actual, predicted, cutoff = .5, ..., event = NULL, na_rm = FALSE) {
  .check_dots(...)
  d <- .decision_inputs(actual, predicted, cutoff, event, na_rm)

  f1Score_(d$actual, d$predicted, cutoff)

}

#' @title F Score
#' @description Calculates the F score and allows different specifications of the beta value (F0.5)
#'
#' @param actual A vector of the labels
#' @param ... Reserved. Supply options by name.
#' @param event Binary event label for vector inputs. Defaults to 1, TRUE or the second
#'   factor level. Character labels use factor order. Other numeric codes require an event.
#' @param na_rm If TRUE, omit rows missing any required input in vector or matrix calls.
#'   The default raises an error on missing values.
#' @param predicted A vector of predicted values
#' @param cutoff A cutoff for the predicted values
#' @param beta the desired beta value (lower increases weight of precision over recall). Defaults to 1
#'
#' @export

fScore <- function(actual, predicted, cutoff = .5, beta = 1, ..., event = NULL, na_rm = FALSE) {
  .check_dots(...)
  d <- .decision_inputs(actual, predicted, cutoff, event, na_rm)

  if (!.plain_numeric(beta) || length(beta) != 1L || !is.finite(beta) || beta <= 0)
    stop("beta must be one finite positive number")
  fScore_(d$actual, d$predicted, cutoff, beta)

}


#' @title Matthews Correlation Coefficient
#' @description Calculates the Matthews Correlation Coefficient
#'
#' @param actual A vector of the labels
#' @param ... Reserved. Supply options by name.
#' @param event Binary event label for vector inputs. Defaults to 1, TRUE or the second
#'   factor level. Character labels use factor order. Other numeric codes require an event.
#' @param na_rm If TRUE, omit rows missing any required input in vector or matrix calls.
#'   The default raises an error on missing values.
#' @param predicted A vector of predicted values
#' @param cutoff A cutoff for the predicted values
#'
#' @examples
#' data(chiccoJurman2020)
#' with(subset(chiccoJurman2020, scenario == "A1"), mcc(actual, predicted, 0.5))
#'
#' @export

mcc <- function(actual, predicted, cutoff, ..., event = NULL, na_rm = FALSE) {
  .check_dots(...)
  d <- .decision_inputs(actual, predicted, cutoff, event, na_rm)
  mcc_(d$actual, d$predicted, cutoff)
}




#' @title kappa statistic
#'
#' @description Calculates kappa statistic. Currently build to handle binary values in \code{actual} vector.
#'
#' @param actual A vector of the labels
#' @param ... Reserved. Supply options by name.
#' @param event Binary event label for vector inputs. Defaults to 1, TRUE or the second
#'   factor level. Character labels use factor order. Other numeric codes require an event.
#' @param na_rm If TRUE, omit rows missing any required input in vector or matrix calls.
#'   The default raises an error on missing values.
#' @param predicted A vector of predicted values
#' @param cutoff A cutoff for the predicted values
#'
#' @export

kappa <- function(actual, predicted, cutoff = .5, ..., event = NULL, na_rm = FALSE) {
  .check_dots(...)
  d <- .decision_inputs(actual, predicted, cutoff, event, na_rm)
  kappa_(d$actual, d$predicted, cutoff)
}

