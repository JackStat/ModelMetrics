#include <Rcpp.h>
#include <climits>
#include "core/weighted_auc.hpp"

// [[Rcpp::export(rng = false)]]
double weighted_auc_(SEXP actual, SEXP predicted, SEXP weights) {
    const R_xlen_t size = XLENGTH(actual);
    if (size < 2 || size > INT_MAX || size != XLENGTH(predicted) || size != XLENGTH(weights))
        Rcpp::stop("Expected aligned weighted AUC inputs of length 2 to INT_MAX");
    const int n = static_cast<int>(size);
    const Rcpp::NumericVector y(actual), x(predicted), w(weights);
    double event = 0, other = 0;
    for (int i = 0; i < n; ++i) {
        if ((y[i] != 0 && y[i] != 1) || !R_FINITE(x[i]) || !R_FINITE(w[i]) || w[i] < 0)
            Rcpp::stop("Invalid weighted AUC input");
        double& largest = y[i] == 1 ? event : other;
        largest = std::max(largest, w[i]);
    }
    if (event == 0 || other == 0) return NA_REAL;
    return modelmetrics::weighted_auc(y.begin(), x.begin(), w.begin(), n, event, other);
}
