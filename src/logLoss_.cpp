#include <Rcpp.h>
using namespace Rcpp;

// [[Rcpp::export]]
double logLoss_(NumericVector actual, NumericVector predicted) {

  NumericVector ll = -1*(actual*log(predicted) + (1-actual)*log(1-predicted));
  double logloss = mean(ll);
  return logloss ;

}


// [[Rcpp::export]]
double mlogLoss_(NumericVector actual, NumericMatrix predicted) {

  const int n = predicted.nrow(), k = predicted.ncol();
  if (!n || actual.size() != n || k < 2) stop("Invalid class dimensions");
  double loss = 0;
  for (int i = 0; i < n; ++i) {
    const double label = actual[i];
    if (!R_FINITE(label) || label < 1 || label > k || label != std::floor(label))
      stop("Invalid class index");
    loss -= std::log(predicted(i, static_cast<int>(label) - 1));
  }
  return loss / n;
}


// [[Rcpp::export]]
double plogLoss_(NumericVector actual, NumericVector predicted) {

  NumericVector pl = log(gamma(actual + 1)) + predicted - log(predicted) * actual;
  double plogloss = mean(pl);
  return plogloss ;

}
