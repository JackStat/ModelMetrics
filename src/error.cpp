#include <Rcpp.h>
#include "label_error.h"
using namespace Rcpp;

// [[Rcpp::export]]
double mae_(NumericVector actual, NumericVector predicted) {
  double mae = mean(abs(actual - predicted));
  return mae;
}


// [[Rcpp::export]]
double ce_(NumericVector actual, NumericVector predicted) {
  if (actual.size() != predicted.size()) {
    stop("actual and predicted must have the same length");
  }
  if (actual.size() == 0) {
    warning("Classification error is undefined for empty inputs");
    return NA_REAL;
  }
  return modelmetrics::label_error(actual.begin(), predicted.begin(), actual.size());
}


// [[Rcpp::export]]
double mse_(NumericVector actual, NumericVector predicted) {

  NumericVector err = (actual-predicted);
  double mse = mean(err*err);
  return mse;

}


// [[Rcpp::export]]
double msle_(NumericVector actual, NumericVector predicted) {

  NumericVector logdiff = (log(1 + actual) - log(1 + predicted));
  NumericVector le = logdiff*logdiff;

  double msle = mean(le);
  return msle;

}


// [[Rcpp::export]]
double rmsle_(NumericVector actual, NumericVector predicted) {

  double rmsle = sqrt(msle_(actual, predicted));
  return rmsle;

}


// [[Rcpp::export]]
double rmse_(NumericVector actual, NumericVector predicted) {

  double rmse = sqrt(mse_(actual, predicted));
  return rmse;

}

